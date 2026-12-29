//! owl からの指示の実行（設計書 9.9.4）。

use crate::auth::Role;
use crate::gossip::{GossipFrame, MAX_LEASE_ANNOUNCEMENT};
use crate::sync::{SyncFrame, object_hash};

use super::packet::fresh_scid;
use super::{Command, ConnId, Driver, Event, MAX_CONNECTIONS, Telemetry};

impl Driver {
    #[allow(clippy::too_many_lines)]
    pub(super) fn command(&mut self, command: Command) {
        match command {
            Command::Connect(to) => {
                // 既に同じ相手へ接続中なら重ねて張らない（Full Mesh の重複防止）。
                // ペアリング・原本取得の明示的な接続も、既存の接続があればそれで足りる。
                if self
                    .conns
                    .iter()
                    .any(|c| c.role == Role::Client && c.remote == to && !c.quic.is_closed())
                {
                    return;
                }
                self.mesh.observe(to, self.epoch.elapsed());
                self.mesh.attempted(to, self.epoch.elapsed());
                let quic = (self.conns.len() < MAX_CONNECTIONS)
                    .then(fresh_scid)
                    .flatten()
                    .and_then(|scid| {
                        let id = quiche::ConnectionId::from_ref(&scid);
                        quiche::connect(None, &id, self.addr, to, &mut self.client)
                            .ok()
                            .map(|quic| (scid, quic))
                    });
                if let Some((scid, quic)) = quic {
                    let id = self.add(scid, quic, Role::Client, to);
                    self.telemetry(Telemetry::Dialing { conn: id, to });
                } else {
                    self.mesh.failed(to, self.epoch.elapsed());
                    self.telemetry(Telemetry::DialFailed { to });
                }
            },
            Command::AuthProof { conn, proof } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_proof(proof);
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::Decline { conn } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_decline();
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::PeerVerdict { conn, accepted } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_verdict(accepted);
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::PairPayload { conn, payload } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    let actions = c.auth.on_local_pair(payload);
                    c.apply(actions, &mut self.pending);
                }
            },
            Command::Announce { seq, hash } => {
                // 自端末が更新されたので在庫は古い。古い在庫のまま告知すると、照合しに来た相手に
                // 「差がない」と答えてしまうため、在庫を求め直し、届いてから告知を流す
                self.held_announcement = Some((seq, hash));
                self.expire_inventory();
            },
            Command::Inventory { request, ids } => {
                self.inventory = ids.into_iter().collect();
                self.inventory_known = true;
                if let Some((waited, again)) = self.refresh
                    && request >= waited
                {
                    if again {
                        self.refresh_inventory(None);
                    } else {
                        self.refresh = None;
                        if let Some((seq, hash)) = self.held_announcement.take() {
                            let entry = self.rumors.announce(seq, hash);
                            let mut peers = 0;
                            for conn in self.conns.iter_mut().filter(|c| c.gossip_open) {
                                conn.send_gossip(&entry, &mut self.pending);
                                peers += 1;
                            }
                            self.telemetry(Telemetry::Announced { seq, peers });
                        }
                    }
                }
                let conns: Vec<ConnId> = self
                    .conns
                    .iter()
                    .filter(|c| c.is_authenticated() && !c.sync_started)
                    .map(|c| c.id)
                    .collect();
                for conn_id in conns {
                    self.start_sync(conn_id);
                }
            },
            Command::ObjectData { request, id, bytes, priority } => {
                if let Some((conn_id, wanted)) = self.pending_objects.remove(&request)
                    && wanted == id
                {
                    let size = bytes.len();
                    let frame = SyncFrame::Object { id, hash: object_hash(&bytes), bytes };
                    self.objects_out
                        .push(size, (conn_id, priority, frame), priority);
                }
            },
            Command::ObjectMissing { request, id } => {
                if let Some((conn_id, _)) = self.pending_objects.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(&SyncFrame::ObjectMissing { id }, &mut self.pending);
                }
            },
            Command::ManifestData { request, seq, bytes } => {
                if let Some(conn_id) = self.pending_manifests.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(&SyncFrame::Manifest { seq, bytes }, &mut self.pending);
                }
            },
            Command::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            } => {
                if let Some((conn_id, evidence)) = self.pending_evidence.remove(&request) {
                    let size = ciphertext.len();
                    let frame = SyncFrame::EvidenceChunk {
                        evidence,
                        offset,
                        total,
                        wrapped,
                        nonce,
                        ciphertext,
                        hash,
                    };
                    self.evidence_out
                        .push(size, (conn_id, frame), false);
                }
            },
            Command::EvidenceRefused { request, reason } => {
                self.evidence_inflight = self.evidence_inflight.saturating_sub(1);
                if let Some((conn_id, evidence)) = self.pending_evidence.remove(&request)
                    && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                {
                    conn.send_sync(
                        &SyncFrame::EvidenceRefused { evidence, reason },
                        &mut self.pending,
                    );
                }
            },
            Command::FetchEvidence { peer, evidence, offset } => {
                let target = self
                    .conns
                    .iter()
                    .find(|c| c.is_authenticated() && c.peer == Some(peer))
                    .map(|c| c.id);
                match target {
                    Some(conn_id) => {
                        if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                            conn.send_sync(
                                &SyncFrame::EvidenceQuery { evidence, offset },
                                &mut self.pending,
                            );
                        }
                    },
                    None => self
                        .pending
                        .push(Event::EvidenceFailed { peer, evidence, reason: 7 }),
                }
            },
            Command::AnnounceLease { announcement } => {
                // owl は保存済みの告知をまとめて渡すので、中継済みのものは重ねて送らない
                if !announcement.is_empty()
                    && announcement.len() <= MAX_LEASE_ANNOUNCEMENT
                    && self.rumors.hear_lease(announcement.clone())
                {
                    for conn in self.conns.iter_mut().filter(|c| c.gossip_open) {
                        conn.send_gossip_frame(
                            &GossipFrame::Lease(announcement.clone()),
                            &mut self.pending,
                        );
                    }
                }
            },
            Command::SendGreeting { conn, bytes } => {
                if let Some(c) = self
                    .conns
                    .iter_mut()
                    .find(|c| c.id == conn && c.is_authenticated())
                {
                    c.send_sync(&SyncFrame::Greeting { bytes }, &mut self.pending);
                }
            },
            Command::SendParcel { conn, bytes } => {
                if let Some(c) = self
                    .conns
                    .iter_mut()
                    .find(|c| c.id == conn && c.is_authenticated())
                {
                    c.send_sync(&SyncFrame::Parcel { bytes }, &mut self.pending);
                }
            },
            Command::Disconnect { conn } => {
                if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn) {
                    c.abort();
                }
            },
            Command::DisconnectPeer { peer } => {
                for c in self
                    .conns
                    .iter_mut()
                    .filter(|c| c.peer == Some(peer))
                {
                    c.abort();
                }
            },
            Command::SyncNow { conn } => {
                self.expire_inventory();
                let conns: Vec<ConnId> = self
                    .conns
                    .iter()
                    .filter(|c| c.is_authenticated() && conn.is_none_or(|wanted| wanted == c.id))
                    .map(|c| c.id)
                    .collect();
                for conn_id in conns {
                    if let Some(c) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                        c.sync_started = false;
                    }
                    self.start_sync(conn_id);
                }
            },
        }
    }
}
