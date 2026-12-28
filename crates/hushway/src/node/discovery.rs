//! mDNS による発見と、Full Mesh の接続計画（設計書 9.10）。

use std::io;
use std::time::Duration;

use tokio::net::UdpSocket;
use tokio::time::Instant;

use crate::mdns;
use crate::mesh::{Existing, MeshAction};

use super::{ANTI_ENTROPY_INTERVAL, Command, ConnId, Driver, MAX_CONNECTIONS, MDNS_INTERVAL};

impl Driver {
    pub(super) async fn periodic(&mut self) {
        let now = Instant::now();
        // 認証済みで未開始の接続の照合を始める
        let unstarted: Vec<ConnId> = self
            .conns
            .iter()
            .filter(|c| c.is_authenticated() && !c.sync_started)
            .map(|c| c.id)
            .collect();
        for conn_id in unstarted {
            self.start_sync(conn_id);
        }
        if now.duration_since(self.last_anti_entropy) >= ANTI_ENTROPY_INTERVAL {
            self.last_anti_entropy = now;
            self.expire_inventory();
            let conns: Vec<ConnId> = self
                .conns
                .iter()
                .filter(|c| c.is_authenticated())
                .map(|c| c.id)
                .collect();
            for conn_id in conns {
                if let Some(conn) = self.conns.iter_mut().find(|c| c.id == conn_id) {
                    conn.sync_started = false;
                }
                self.start_sync(conn_id);
            }
        }
        self.mdns(now).await;
        self.apply_mesh_plan();
    }

    /// Full Mesh の接続計画を適用する：発見した相手へ接続し、重複を閉じる。
    pub(super) fn apply_mesh_plan(&mut self) {
        let existing: Vec<Existing> = self
            .conns
            .iter()
            .filter(|c| !c.quic.is_closed())
            .map(|c| Existing {
                conn: c.id.0,
                addr: c.remote,
                role: c.role,
                peer: c.peer,
                run: c.auth.peer_run(),
                authenticated: c.is_authenticated(),
            })
            .collect();
        let actions =
            self.mesh
                .plan(self.addr, self.local, &existing, MAX_CONNECTIONS, self.epoch.elapsed());
        for action in actions {
            match action {
                MeshAction::Dial(to) => self.command(Command::Connect(to)),
                MeshAction::Close(conn) => {
                    if let Some(c) = self
                        .conns
                        .iter_mut()
                        .find(|c| c.id == ConnId(conn))
                    {
                        c.abort();
                    }
                },
            }
        }
    }

    pub(super) async fn mdns(&mut self, now: Instant) {
        if self.discovery.value.is_empty() {
            return;
        }
        if self.mdns_socket.is_none() {
            let socket =
                UdpSocket::bind((std::net::Ipv4Addr::UNSPECIFIED, mdns::MULTICAST.1)).await;
            if let Ok(socket) = socket {
                let _ignored =
                    socket.join_multicast_v4(mdns::MULTICAST.0, std::net::Ipv4Addr::UNSPECIFIED);
                // 自分の広告を受け取って自分へ接続しない（全アドレスで待ち受ける広告は送信元で解くため）
                let _ignored = socket.set_multicast_loop_v4(false);
                self.mdns_socket = Some(socket);
            } else {
                return;
            }
        }
        if self.mdns_socket_v6.is_none()
            && let Ok(socket) = mdns::bind_v6_only(mdns::MULTICAST_V6.1)
        {
            let _ignored = socket.join_multicast_v6(&mdns::MULTICAST_V6.0, 0);
            let _ignored = socket.set_multicast_loop_v6(false);
            self.mdns_socket_v6 = Some(socket);
        }
        let due = self
            .last_mdns
            .is_none_or(|last| now.duration_since(last) >= MDNS_INTERVAL);
        if due {
            self.last_mdns = Some(now);
            // 短い起動は、相手を見つけるだけで自分を広告しない（つながれても、すぐに止まる）
            let advertisement = self.discovery.advertise.then(|| {
                let instance = hex_bytes(self.discovery.value.get(..8).unwrap_or_default());
                mdns::advertisement(&instance, &self.discovery.value, self.addr)
            });
            if let Some(socket) = &self.mdns_socket {
                if let Some(packet) = &advertisement {
                    let _ignored = socket.send_to(packet, mdns::MULTICAST).await;
                }
                let _ignored = socket
                    .send_to(&mdns::query(), mdns::MULTICAST)
                    .await;
            }
            if let Some(socket) = &self.mdns_socket_v6 {
                if let Some(packet) = &advertisement {
                    let _ignored = socket.send_to(packet, mdns::MULTICAST_V6).await;
                }
                let _ignored = socket
                    .send_to(&mdns::query(), mdns::MULTICAST_V6)
                    .await;
            }
        }
        // 届いた広告を読み、同じ組織の端末に接続する（認証までは同期しない）
        let mut buf = [0_u8; 2048];
        let mut found_addrs = Vec::new();
        if let Some(socket) = &self.mdns_socket {
            while let Ok((len, from)) =
                tokio::time::timeout(Duration::from_millis(1), socket.recv_from(&mut buf))
                    .await
                    .unwrap_or_else(|_| Err(io::Error::from(io::ErrorKind::WouldBlock)))
            {
                if let Some(found) = mdns::parse_advertisement(buf.get(..len).unwrap_or_default()) {
                    let ours = hex_bytes(&self.discovery.value);
                    let reachable = mdns::reachable_at(&found, from);
                    if found.org == ours && reachable != self.addr {
                        found_addrs.push(reachable);
                    }
                }
            }
        }
        if let Some(socket) = &self.mdns_socket_v6 {
            while let Ok((len, from)) =
                tokio::time::timeout(Duration::from_millis(1), socket.recv_from(&mut buf))
                    .await
                    .unwrap_or_else(|_| Err(io::Error::from(io::ErrorKind::WouldBlock)))
            {
                if let Some(found) = mdns::parse_advertisement(buf.get(..len).unwrap_or_default()) {
                    let ours = hex_bytes(&self.discovery.value);
                    let reachable = mdns::reachable_at(&found, from);
                    if found.org == ours && reachable != self.addr {
                        found_addrs.push(reachable);
                    }
                }
            }
        }
        for addr in found_addrs {
            self.mesh.observe(addr, self.epoch.elapsed());
        }
        self.apply_mesh_plan();
    }
}

fn hex_bytes(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut acc, b| {
        let _ignored = write!(acc, "{b:02x}");
        acc
    })
}
