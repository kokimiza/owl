//! 在庫の照合と、記録・原本の受け渡し（設計書 9.11.4・9.11.5）。

use crate::sync::{
    IdRange, LEAF_IDS, MAX_EVIDENCE_TRANSFERS, SyncFrame, missing, range_digest, range_ids,
};

use crate::auth::PeerId;

use super::{ConnId, Driver, Event};

impl Driver {
    pub(super) const fn request(&mut self) -> u64 {
        let request = self.next_request;
        self.next_request += 1;
        request
    }

    /// 持っている在庫が古くなったので、求め直す。返事を待っている間なら、届いた後にもう一度だけ求める
    /// （同じ問い合わせを重ねて owl を埋めない）。
    pub(super) fn expire_inventory(&mut self) {
        self.expire_inventory_for(None);
    }

    /// 照合を始めた相手を付けて、在庫を求め直す。相手が失効していれば、owl が接続を切る。
    pub(super) fn expire_inventory_for(&mut self, from: Option<PeerId>) {
        self.inventory_known = false;
        match &mut self.refresh {
            Some((_, again)) => *again = true,
            None => self.refresh_inventory(from),
        }
    }

    /// 在庫を owl に求める。
    pub(super) fn refresh_inventory(&mut self, from: Option<PeerId>) {
        let request = self.request();
        self.refresh = Some((request, false));
        self.pending
            .push(Event::InventoryRequest { request, from });
    }

    pub(super) fn start_sync(&mut self, conn_id: ConnId) {
        if !self.inventory_known {
            // 届けば、未開始の接続の照合をまとめて始める
            if self.refresh.is_none() {
                let from = self
                    .conns
                    .iter()
                    .find(|c| c.id == conn_id && c.is_authenticated())
                    .and_then(|c| c.peer);
                self.refresh_inventory(from);
            }
            return;
        }
        if let Some(conn) = self
            .conns
            .iter_mut()
            .find(|c| c.id == conn_id && c.is_authenticated())
        {
            conn.sync_started = true;
            conn.send_sync(&SyncFrame::ManifestQuery, &mut self.pending);
            conn.send_sync(&SyncFrame::RangeQuery { range: IdRange::all() }, &mut self.pending);
        }
    }

    #[allow(clippy::too_many_lines)]
    pub(super) fn sync_frames(&mut self, frames: Vec<(ConnId, SyncFrame)>) {
        for (conn_id, frame) in frames {
            let Some(peer) = self
                .conns
                .iter()
                .find(|c| c.id == conn_id && c.is_authenticated())
                .and_then(|c| c.peer)
            else {
                continue;
            };
            match frame {
                SyncFrame::RangeQuery { range } => {
                    let (count, hash) = range_digest(&self.inventory, range);
                    let ids = if count <= u64::try_from(LEAF_IDS).unwrap_or(u64::MAX) {
                        range_ids(&self.inventory, range)
                    } else {
                        Vec::new()
                    };
                    if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                        conn.send_sync(
                            &SyncFrame::RangeReply { range, count, hash, ids },
                            &mut self.pending,
                        );
                    }
                },
                SyncFrame::RangeReply { range, count, hash, ids } => {
                    let (local_count, local_hash) = range_digest(&self.inventory, range);
                    if count == local_count && hash == local_hash {
                        continue;
                    }
                    if !ids.is_empty() || count <= u64::try_from(LEAF_IDS).unwrap_or(u64::MAX) {
                        let want = missing(&self.inventory, &ids);
                        if !want.is_empty()
                            && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                        {
                            conn.send_sync(&SyncFrame::Want { ids: want }, &mut self.pending);
                        }
                    } else if let Some((left, right)) = range.split()
                        && let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id)
                    {
                        conn.send_sync(&SyncFrame::RangeQuery { range: left }, &mut self.pending);
                        conn.send_sync(&SyncFrame::RangeQuery { range: right }, &mut self.pending);
                    }
                },
                SyncFrame::Want { ids } => {
                    for id in ids.into_iter().take(1024) {
                        let request = self.request();
                        let _ignored = self
                            .pending_objects
                            .insert(request, (conn_id, id));
                        self.pending
                            .push(Event::ObjectRequest { request, id, from: peer });
                    }
                },
                SyncFrame::Object { id, hash, bytes } => {
                    let _ignored = self.inventory.insert(id);
                    self.mesh.retry_sooner();
                    self.pending.push(Event::ReceivedObject {
                        conn: conn_id,
                        from: peer,
                        id,
                        hash,
                        bytes,
                    });
                },
                SyncFrame::ObjectMissing { .. } => {},
                SyncFrame::Greeting { bytes } => {
                    self.pending
                        .push(Event::GreetingReceived { conn: conn_id, from: peer, bytes });
                },
                SyncFrame::Parcel { bytes } => {
                    self.pending
                        .push(Event::ParcelReceived { conn: conn_id, from: peer, bytes });
                },
                SyncFrame::ManifestQuery => {
                    let request = self.request();
                    let _ignored = self.pending_manifests.insert(request, conn_id);
                    self.pending
                        .push(Event::ManifestRequest { request, from: peer });
                },
                SyncFrame::Manifest { bytes, .. } => {
                    if !bytes.is_empty() {
                        self.pending.push(Event::ReceivedManifest {
                            conn: conn_id,
                            from: peer,
                            bytes,
                        });
                    }
                },
                SyncFrame::EvidenceQuery { evidence, offset } => {
                    if self.evidence_inflight >= MAX_EVIDENCE_TRANSFERS {
                        if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                            conn.send_sync(
                                &SyncFrame::EvidenceRefused { evidence, reason: 6 },
                                &mut self.pending,
                            );
                        }
                        continue;
                    }
                    self.evidence_inflight += 1;
                    let request = self.request();
                    let _ignored = self
                        .pending_evidence
                        .insert(request, (conn_id, evidence));
                    self.pending.push(Event::EvidenceRequest {
                        request,
                        conn: conn_id,
                        from: peer,
                        evidence,
                        offset,
                    });
                },
                SyncFrame::EvidenceChunk {
                    evidence,
                    offset,
                    total,
                    wrapped,
                    nonce,
                    ciphertext,
                    hash,
                } => {
                    self.pending.push(Event::EvidenceChunk {
                        conn: conn_id,
                        from: peer,
                        evidence,
                        offset,
                        total,
                        wrapped,
                        nonce,
                        ciphertext,
                        hash,
                    });
                },
                SyncFrame::EvidenceRefused { evidence, reason } => {
                    self.pending
                        .push(Event::EvidenceFailed { peer, evidence, reason });
                },
            }
        }
    }

    /// 帯域の上限の中で、待っている記録と原本を送る。閉じた接続の分は捨てる。
    pub(super) fn release(&mut self) {
        let now = self.epoch.elapsed();
        while let Some((conn_id, priority, frame)) = self.objects_out.pop(now) {
            if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                if priority {
                    conn.send_sync_priority(&frame, &mut self.pending);
                } else {
                    conn.send_sync(&frame, &mut self.pending);
                }
            }
        }
        while let Some((conn_id, frame)) = self.evidence_out.pop(now) {
            self.evidence_inflight = self.evidence_inflight.saturating_sub(1);
            if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                conn.send_evidence(&frame, &mut self.pending);
            }
        }
    }
}
