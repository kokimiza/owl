//! 一つの接続：ストリームの読み書きと、認証の進み方（設計書 9.10）。

use std::net::SocketAddr;

use crate::auth::{Action, AuthFrame, AuthHandshake, AuthStatus, PeerId, RejectReason, Role};
use crate::exporter::{self};
use crate::frame::{self, FrameReader};
use crate::gossip::{GOSSIP_FRAME_MAX, GossipEntry, GossipFrame};
use crate::outbox::Outbox;
use crate::sync::{SYNC_FRAME_MAX, SyncFrame};

use super::{
    AUTH_FRAME_MAX, AUTH_STREAM, AUTH_URGENCY, CLIENT_EVIDENCE_STREAM, CLIENT_GOSSIP_STREAM,
    CLIENT_SYNC_STREAM, CLOSE_AUTH, ConnId, Event, SERVER_EVIDENCE_STREAM, SERVER_GOSSIP_STREAM,
    SERVER_SYNC_STREAM, Telemetry,
};

/// 認証用以外の既知のストリームにデータが届いたときの扱い。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StreamGate {
    /// 読んで処理する
    Read,
    /// 読まずに置く（流量制御で量は限られ、owl には渡らない）
    Hold,
    /// 接続を切る
    Refuse,
}

/// 告知は認証が済むまで読まずに置く（FR-MEM-001）。同期・原本は、相手の証明を
/// 受け入れた後に相手の判定とすれ違って届く分だけ置き、それより前は切る
/// （NFR-SEC-014）。
const fn stream_gate(gossip: bool, authenticated: bool, peer_proof_accepted: bool) -> StreamGate {
    if authenticated {
        StreamGate::Read
    } else if gossip || peer_proof_accepted {
        StreamGate::Hold
    } else {
        StreamGate::Refuse
    }
}

/// 一つの接続。
#[allow(clippy::struct_excessive_bools)]
pub(super) struct Conn {
    pub(super) id: ConnId,
    /// 自分が選んだ接続 ID（相手から届くパケットの宛先。待ち受けた側では Retry で渡した値）
    pub(super) scid: Vec<u8>,
    pub(super) quic: quiche::Connection,
    pub(super) role: Role,
    /// 相手のアドレス（接続した側では相手の待ち受け、受けた側では相手の送信元）
    pub(super) remote: SocketAddr,
    pub(super) auth: AuthHandshake,
    pub(super) reader: FrameReader,
    pub(super) started: bool,
    pub(super) peer: Option<PeerId>,
    pub(super) gossip_reader: FrameReader,
    /// 自分の告知のストリームを開いたか（認証の後に一度だけ）
    pub(super) gossip_open: bool,
    /// 流量制御で書けなかった残り
    pub(super) auth_out: Outbox,
    pub(super) gossip_out: Outbox,
    pub(super) sync_reader: FrameReader,
    pub(super) evidence_reader: FrameReader,
    pub(super) sync_out: Outbox,
    pub(super) evidence_out: Outbox,
    pub(super) sync_open: bool,
    pub(super) sync_started: bool,
}

impl Conn {
    pub(super) fn routes(&self, dcid: &[u8]) -> bool {
        self.scid == dcid
    }

    /// 自分の告知を送るストリームと、相手の告知が届くストリーム。
    pub(super) const fn sync_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_SYNC_STREAM, SERVER_SYNC_STREAM),
            Role::Server => (SERVER_SYNC_STREAM, CLIENT_SYNC_STREAM),
        }
    }

    pub(super) const fn evidence_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_EVIDENCE_STREAM, SERVER_EVIDENCE_STREAM),
            Role::Server => (SERVER_EVIDENCE_STREAM, CLIENT_EVIDENCE_STREAM),
        }
    }

    pub(super) const fn gossip_streams(&self) -> (u64, u64) {
        match self.role {
            Role::Client => (CLIENT_GOSSIP_STREAM, SERVER_GOSSIP_STREAM),
            Role::Server => (SERVER_GOSSIP_STREAM, CLIENT_GOSSIP_STREAM),
        }
    }

    pub(super) fn is_authenticated(&self) -> bool {
        self.auth.status() == AuthStatus::Authenticated
    }

    /// ハンドシェイクの後の認証を進め、届いたストリームを読む。届いた告知は `heard` に足す。
    pub(super) fn drive(
        &mut self,
        out: &mut Vec<Event>,
        heard: &mut Vec<(ConnId, GossipFrame)>,
        sync: &mut Vec<(ConnId, SyncFrame)>,
    ) {
        if self.quic.is_closed() || self.quic.is_draining() || !self.quic.is_established() {
            return;
        }
        if !self.started {
            self.started = true;
            out.push(Event::Telemetry(Telemetry::Established { conn: self.id, role: self.role }));
            let _ignored = self
                .quic
                .stream_priority(AUTH_STREAM, AUTH_URGENCY, false);
            let actions = self.auth.start();
            self.apply(actions, out);
        }
        if !self.pump(AUTH_STREAM, out)
            || !self.pump(self.gossip_streams().0, out)
            || !self.pump(self.sync_streams().0, out)
            || !self.pump(self.evidence_streams().0, out)
        {
            return;
        }
        let readable: Vec<u64> = self.quic.readable().collect();
        for stream in readable {
            if stream == AUTH_STREAM {
                self.read_auth(out);
            } else if stream == self.gossip_streams().1 {
                // 認証が済む前の告知は読まずに置く。owl には渡らず、量は流量制御で限られる
                // （FR-MEM-001）。認証が失敗すれば接続ごと閉じる
                if stream_gate(true, self.is_authenticated(), self.auth.peer_proof_accepted())
                    == StreamGate::Read
                    && !self.read_gossip(out, heard)
                {
                    return;
                }
            } else if stream == self.sync_streams().1 || stream == self.evidence_streams().1 {
                // 同期・原本は、相手の判定とすれ違って届く分だけ読まずに置き、
                // 相手の証明を受け入れる前に届いたものは接続を切る（NFR-SEC-014）
                match stream_gate(false, self.is_authenticated(), self.auth.peer_proof_accepted()) {
                    StreamGate::Read => {
                        if !self.read_sync(stream, out, sync) {
                            return;
                        }
                    },
                    StreamGate::Hold => {},
                    StreamGate::Refuse => {
                        out.push(Event::Telemetry(Telemetry::StreamRefused {
                            conn: self.id,
                            stream,
                        }));
                        self.abort();
                        return;
                    },
                }
            } else if self.is_authenticated() {
                let _ignored = self
                    .quic
                    .stream_shutdown(stream, quiche::Shutdown::Read, 0);
            } else {
                out.push(Event::Telemetry(Telemetry::StreamRefused { conn: self.id, stream }));
                self.abort();
                return;
            }
        }
    }

    pub(super) fn read_auth(&mut self, out: &mut Vec<Event>) {
        let mut buf = [0_u8; 4096];
        while let Ok((len, _fin)) = self.quic.stream_recv(AUTH_STREAM, &mut buf) {
            let frames = self
                .reader
                .push(buf.get(..len).unwrap_or_default());
            let decoded: Result<Vec<AuthFrame>, ()> = frames.map_err(drop).and_then(|frames| {
                frames
                    .iter()
                    .map(|f| AuthFrame::decode(f).map_err(drop))
                    .collect()
            });
            let Ok(decoded) = decoded else {
                self.reject(RejectReason::ProtocolViolation, out);
                return;
            };
            for frame in decoded {
                let actions = self.auth.on_frame(frame);
                self.apply(actions, out);
            }
        }
    }

    /// 相手の告知を読む。読めない告知が届いたら接続を切って `false`。
    pub(super) fn read_gossip(
        &mut self,
        out: &mut Vec<Event>,
        heard: &mut Vec<(ConnId, GossipFrame)>,
    ) -> bool {
        let stream = self.gossip_streams().1;
        let mut buf = [0_u8; 4096];
        while let Ok((len, _fin)) = self.quic.stream_recv(stream, &mut buf) {
            let entries: Result<Vec<GossipFrame>, ()> = self
                .gossip_reader
                .push(buf.get(..len).unwrap_or_default())
                .map_err(drop)
                .and_then(|frames| {
                    frames
                        .iter()
                        .map(|f| GossipFrame::decode(f).map_err(drop))
                        .collect()
                });
            let Ok(entries) = entries else {
                out.push(Event::Telemetry(Telemetry::GossipRefused { conn: self.id }));
                self.abort();
                return false;
            };
            heard.extend(entries.into_iter().map(|e| (self.id, e)));
        }
        true
    }

    /// 自分の告知のストリームで告知を送る。
    pub(super) fn send_gossip(&mut self, entry: &GossipEntry, out: &mut Vec<Event>) {
        self.send_gossip_frame(&GossipFrame::Entry(entry.clone()), out);
    }

    pub(super) fn send_gossip_frame(&mut self, frame: &GossipFrame, out: &mut Vec<Event>) {
        let stream = self.gossip_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), GOSSIP_FRAME_MAX, out);
    }

    pub(super) fn read_sync(
        &mut self,
        stream: u64,
        out: &mut Vec<Event>,
        sync: &mut Vec<(ConnId, SyncFrame)>,
    ) -> bool {
        let mut buf = vec![0_u8; 65536];
        while let Ok((len, _fin)) = self.quic.stream_recv(stream, &mut buf) {
            let reader = if stream == self.sync_streams().1 {
                &mut self.sync_reader
            } else {
                &mut self.evidence_reader
            };
            let frames = reader.push(buf.get(..len).unwrap_or_default());
            let decoded: Result<Vec<SyncFrame>, ()> = frames.map_err(drop).and_then(|frames| {
                frames
                    .iter()
                    .map(|f| SyncFrame::decode(f).ok_or(()))
                    .collect()
            });
            let Ok(decoded) = decoded else {
                out.push(Event::Telemetry(Telemetry::StreamRefused { conn: self.id, stream }));
                self.abort();
                return false;
            };
            sync.extend(decoded.into_iter().map(|f| (self.id, f)));
        }
        true
    }

    pub(super) fn send_sync(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.sync_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), SYNC_FRAME_MAX, out);
    }

    /// 構成員の変更・鍵の更新を含む Tx は送信待ちの先頭側に入れる（9.11.5）。
    pub(super) fn send_sync_priority(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.sync_streams().0;
        let queued = frame::encode(&frame.encode(), SYNC_FRAME_MAX)
            .is_ok_and(|framed| self.outbox(stream).push_priority(&framed).is_ok());
        if !queued {
            out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
            self.abort();
            return;
        }
        let _sent = self.pump(stream, out);
    }

    pub(super) fn send_evidence(&mut self, frame: &SyncFrame, out: &mut Vec<Event>) {
        let stream = self.evidence_streams().0;
        let _sent = self.send_framed(stream, &frame.encode(), SYNC_FRAME_MAX, out);
    }

    /// フレームにして送信待ちに足し、書けるだけ書く。残りは書けるようになってから送る。
    /// 相手が読まずに上限まで溜まったら接続を切って `false`。
    pub(super) fn send_framed(
        &mut self,
        stream: u64,
        bytes: &[u8],
        max: usize,
        out: &mut Vec<Event>,
    ) -> bool {
        let queued =
            frame::encode(bytes, max).is_ok_and(|framed| self.outbox(stream).push(&framed).is_ok());
        if !queued {
            out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
            self.abort();
            return false;
        }
        self.pump(stream, out)
    }

    /// 送信待ちを書けるだけ書く。ストリームが使えなくなっていたら接続を切って `false`。
    pub(super) fn pump(&mut self, stream: u64, out: &mut Vec<Event>) -> bool {
        let sync_stream = self.sync_streams().0;
        let evidence_stream = self.evidence_streams().0;
        let Self {
            quic,
            auth_out,
            gossip_out,
            sync_out,
            evidence_out,
            ..
        } = self;
        let outbox = if stream == AUTH_STREAM {
            auth_out
        } else if stream == sync_stream {
            sync_out
        } else if stream == evidence_stream {
            evidence_out
        } else {
            gossip_out
        };
        if outbox
            .pump(|bytes| quic.stream_send(stream, bytes, false))
            .is_ok()
        {
            return true;
        }
        out.push(Event::Telemetry(Telemetry::StreamBlocked { conn: self.id, stream }));
        self.abort();
        false
    }

    pub(super) const fn outbox(&mut self, stream: u64) -> &mut Outbox {
        if stream == AUTH_STREAM {
            &mut self.auth_out
        } else if stream == self.sync_streams().0 {
            &mut self.sync_out
        } else if stream == self.evidence_streams().0 {
            &mut self.evidence_out
        } else {
            &mut self.gossip_out
        }
    }

    /// 状態機械の求める動作を行う。
    pub(super) fn apply(&mut self, actions: Vec<Action>, out: &mut Vec<Event>) {
        for action in actions {
            match action {
                Action::Send(frame) => {
                    // 認証のフレームは小さく、ストリームの窓に必ず収まる。収まらなければ続けない
                    if !self.send_framed(AUTH_STREAM, &frame.encode(), AUTH_FRAME_MAX, out) {
                        return;
                    }
                },
                Action::Challenge { claimed } => {
                    self.peer = Some(claimed);
                    let Ok(exporter) = exporter::peer_auth_exporter(&mut self.quic) else {
                        self.abort();
                        return;
                    };
                    out.push(Event::AuthChallenge {
                        conn: self.id,
                        exporter,
                        role: self.role,
                        claimed,
                    });
                },
                Action::PeerProof(proof) => out.push(Event::PeerProof { conn: self.id, proof }),
                Action::Authenticated => {
                    if let Some(peer) = self.peer {
                        out.push(Event::Telemetry(Telemetry::Authenticated {
                            conn: self.id,
                            peer,
                        }));
                        out.push(Event::Authenticated { conn: self.id, peer });
                    }
                },
                Action::PairPayload(payload) => {
                    out.push(Event::PairPayload { conn: self.id, payload });
                },
                Action::Reject(reason) => self.reject(reason, out),
            }
        }
    }

    pub(super) fn reject(&mut self, reason: RejectReason, out: &mut Vec<Event>) {
        out.push(Event::Telemetry(Telemetry::AuthRejected { conn: self.id, reason }));
        self.abort();
    }

    pub(super) fn abort(&mut self) {
        let _ignored = self.quic.close(true, CLOSE_AUTH, b"");
    }
}

#[cfg(test)]
mod tests {
    use super::{StreamGate, stream_gate};

    #[test]
    fn fr_mem_001_gossip_before_authentication_is_held_unread() {
        assert_eq!(stream_gate(true, false, false), StreamGate::Hold);
        assert_eq!(stream_gate(true, false, true), StreamGate::Hold);
        assert_eq!(stream_gate(true, true, true), StreamGate::Read);
    }

    #[test]
    fn nfr_sec_014_sync_and_evidence_before_peer_proof_are_refused() {
        assert_eq!(stream_gate(false, false, false), StreamGate::Refuse);
        assert_eq!(stream_gate(false, false, true), StreamGate::Hold);
        assert_eq!(stream_gate(false, true, true), StreamGate::Read);
    }
}
