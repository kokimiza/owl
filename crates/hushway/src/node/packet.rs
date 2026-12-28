//! データグラムの送受信と、接続の受け付け（設計書 9.10）。

use std::net::SocketAddr;
use std::time::Duration;

use crate::auth::{AuthHandshake, Role};
use crate::frame::FrameReader;
use crate::gossip::GOSSIP_FRAME_MAX;
use crate::outbox::Outbox;
use crate::retry::{self};
use crate::sync::SYNC_FRAME_MAX;

use super::conn::Conn;
use super::{
    AUTH_FRAME_MAX, AUTH_OUTBOX, ConnId, Driver, Event, GOSSIP_OUTBOX, MAX_CONNECTIONS,
    MAX_DATAGRAM, MIN_INITIAL, SYNC_OUTBOX, Telemetry,
};

impl Driver {
    pub(super) fn receive(&mut self, datagram: &mut [u8], from: SocketAddr) {
        let Ok(header) = quiche::Header::from_slice(datagram, quiche::MAX_CONN_ID_LEN) else {
            return;
        };
        let opens = header.ty == quiche::Type::Initial
            && datagram.len() >= MIN_INITIAL
            && quiche::version_is_supported(header.version);
        let index = match self
            .conns
            .iter()
            .position(|c| c.routes(&header.dcid))
        {
            Some(index) => index,
            // ponytail: 版の交渉（Version Negotiation）は省く。LAN の hushway 同士だけが相手
            None if opens => match self.admit(&header, from) {
                Some(index) => index,
                None => return,
            },
            None => return,
        };
        let to = self.addr;
        if let Some(conn) = self.conns.get_mut(index) {
            // 受け取りの失敗は接続の状態に表れ、閉じれば知らせる
            let _ignored = conn
                .quic
                .recv(datagram, quiche::RecvInfo { from, to });
        }
    }

    /// トークンのない Initial には Retry で答え、接続の状態を持たない。送信元を確かめられた Initial だけ受け付ける
    /// （RFC 9000 8.1.2。送信元を偽った Initial で接続の枠を使い切らせない）。
    pub(super) fn admit(&mut self, header: &quiche::Header<'_>, from: SocketAddr) -> Option<usize> {
        let now = self.epoch.elapsed();
        match header.token.as_deref() {
            None | Some([]) => {
                self.retry(header, from, now);
                None
            },
            Some(token) => {
                // 偽造・別のアドレス・期限切れのトークンには答えない
                let odcid = retry::validate(&self.retry_key, now, from, token, &header.dcid)?;
                self.accept(header.dcid.to_vec(), &odcid, from)
            },
        }
    }

    pub(super) fn retry(&mut self, header: &quiche::Header<'_>, from: SocketAddr, now: Duration) {
        let Some(scid) = fresh_scid() else {
            return;
        };
        let Some(token) = retry::mint(&self.retry_key, now, from, &header.dcid, &scid) else {
            return;
        };
        let mut packet = vec![0_u8; MAX_DATAGRAM];
        if let Ok(len) = quiche::retry(
            &header.scid,
            &header.dcid,
            &quiche::ConnectionId::from_ref(&scid),
            &token,
            header.version,
            &mut packet,
        ) {
            packet.truncate(len);
            self.retries.push((packet, from));
        }
    }

    pub(super) fn accept(
        &mut self,
        scid: Vec<u8>,
        odcid: &[u8],
        from: SocketAddr,
    ) -> Option<usize> {
        if self.conns.len() >= MAX_CONNECTIONS {
            self.telemetry(Telemetry::TooManyConnections { from });
            return None;
        }
        let quic = quiche::accept(
            &quiche::ConnectionId::from_ref(&scid),
            Some(&quiche::ConnectionId::from_ref(odcid)),
            self.addr,
            from,
            &mut self.server,
        )
        .ok()?;
        let id = self.add(scid, quic, Role::Server, from);
        self.telemetry(Telemetry::Incoming { conn: id, from });
        Some(self.conns.len().saturating_sub(1))
    }

    pub(super) fn add(
        &mut self,
        scid: Vec<u8>,
        quic: quiche::Connection,
        role: Role,
        remote: SocketAddr,
    ) -> ConnId {
        let id = ConnId(self.next);
        self.next += 1;
        self.conns.push(Conn {
            id,
            scid,
            quic,
            role,
            remote,
            auth: AuthHandshake::new(role, self.local, self.run),
            reader: FrameReader::new(AUTH_FRAME_MAX),
            started: false,
            peer: None,
            gossip_reader: FrameReader::new(GOSSIP_FRAME_MAX),
            gossip_open: false,
            auth_out: Outbox::new(AUTH_OUTBOX),
            gossip_out: Outbox::new(GOSSIP_OUTBOX),
            sync_reader: FrameReader::new(SYNC_FRAME_MAX),
            evidence_reader: FrameReader::new(SYNC_FRAME_MAX),
            sync_out: Outbox::new(SYNC_OUTBOX),
            evidence_out: Outbox::new(SYNC_OUTBOX),
            sync_open: false,
            sync_started: false,
        });
        id
    }

    /// 各接続の送れるだけのデータグラムを送る。
    pub(super) async fn flush(&mut self) {
        for (packet, to) in self.retries.drain(..) {
            if let Err(e) = self.socket.send_to(&packet, to).await {
                self.pending
                    .push(Event::Telemetry(Telemetry::SendFailed { kind: e.kind() }));
            }
        }
        let mut packet = [0_u8; MAX_DATAGRAM];
        for conn in &mut self.conns {
            // ペーシング（9.11.5）：quiche の示す送信時刻まで待ってから送る
            while let Ok((len, info)) = conn.quic.send(&mut packet) {
                if let Some(wait) = info
                    .at
                    .checked_duration_since(std::time::Instant::now())
                {
                    tokio::time::sleep(wait).await;
                }
                let datagram = packet.get(..len).unwrap_or_default();
                if let Err(e) = self.socket.send_to(datagram, info.to).await {
                    self.pending
                        .push(Event::Telemetry(Telemetry::SendFailed { kind: e.kind() }));
                    break;
                }
            }
        }
    }
}

/// 推測できない接続 ID を作る。
pub(super) fn fresh_scid() -> Option<Vec<u8>> {
    let mut id = vec![0_u8; quiche::MAX_CONN_ID_LEN];
    boring::rand::rand_bytes(&mut id).ok()?;
    Some(id)
}
