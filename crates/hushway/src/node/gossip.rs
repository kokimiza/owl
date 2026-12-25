//! 告知の送受信と中継（設計書 9.11.2）。

use crate::gossip::{GossipFrame, Heard};

use super::{ConnId, Driver, EVIDENCE_URGENCY, Event, GOSSIP_URGENCY, SYNC_URGENCY, Telemetry};

impl Driver {
    /// 認証が済んだ接続に知っている告知を送り、届いた告知を判断して owl に知らせ、中継する。
    pub(super) fn gossip(&mut self, heard: Vec<(ConnId, GossipFrame)>) {
        let known = self.rumors.known();
        for conn in &mut self.conns {
            if conn.is_authenticated() && !conn.sync_open {
                conn.sync_open = true;
                let sync_stream = conn.sync_streams().0;
                let evidence_stream = conn.evidence_streams().0;
                let _ignored = conn
                    .quic
                    .stream_priority(sync_stream, SYNC_URGENCY, false);
                let _ignored = conn
                    .quic
                    .stream_priority(evidence_stream, EVIDENCE_URGENCY, true);
            }
            if conn.is_authenticated() && !conn.gossip_open {
                conn.gossip_open = true;
                let own = conn.gossip_streams().0;
                let _ignored = conn
                    .quic
                    .stream_priority(own, GOSSIP_URGENCY, true);
                for entry in &known {
                    conn.send_gossip(entry, &mut self.pending);
                }
                for announcement in self.rumors.known_leases() {
                    conn.send_gossip_frame(&GossipFrame::Lease(announcement), &mut self.pending);
                }
            }
        }
        for (from, frame) in heard {
            let Some(sender) = self
                .conns
                .iter()
                .find(|c| c.id == from && c.is_authenticated())
                .and_then(|c| c.peer)
            else {
                continue;
            };
            let entry = match frame {
                GossipFrame::Entry(entry) => entry,
                GossipFrame::Lease(announcement) => {
                    if self.rumors.hear_lease(announcement.clone()) {
                        self.conns
                            .iter_mut()
                            .filter(|c| c.id != from && c.gossip_open)
                            .for_each(|c| {
                                c.send_gossip_frame(
                                    &GossipFrame::Lease(announcement.clone()),
                                    &mut self.pending,
                                );
                            });
                        self.pending.push(Event::LeaseAnnounced {
                            conn: from,
                            from: sender,
                            announcement,
                        });
                    }
                    continue;
                },
            };
            let verdict = self.rumors.hear(sender, entry.clone());
            if verdict == Heard::Ignored {
                continue;
            }
            self.pending
                .push(Event::Telemetry(Telemetry::GossipHeard {
                    conn: from,
                    origin: entry.origin,
                    seq: entry.seq,
                }));
            if verdict == Heard::NotifyAndRelay {
                self.conns
                    .iter_mut()
                    .filter(|c| c.id != from && c.gossip_open)
                    .for_each(|c| c.send_gossip(&entry, &mut self.pending));
            }
            self.pending.push(Event::ManifestAnnounced {
                conn: from,
                origin: entry.origin,
                seq: entry.seq,
                hash: entry.hash,
            });
        }
    }
}
