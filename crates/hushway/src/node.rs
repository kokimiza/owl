//! 1 つの UDP ソケットで複数の QUIC 接続を待ち受け・接続する駆動部（設計書 9.10）。
//!
//! 受け取ったデータグラムは宛先の接続 ID で接続に振り分ける。認証（[`crate::auth`]）は
//! クライアントの双方向ストリーム 0 で行う。告知は認証が済むまで読まずに置き、
//! 同期・原本は相手の証明を受け入れる前に届いたら接続を切る。
//!
//! owl とのやり取りは [`Command`] と [`Event`] で行う（IPC の 9.9.4 に対応する）。
//! 通信の様子は [`Telemetry`] として流す。型の決まった値だけで、自由な文字列・Exporter の値・証明は含まない。
//! テレメトリは揮発性で、owl が受け取りきれなければ捨てる。

mod command;
mod conn;
mod discovery;
mod gossip;
mod message;
mod packet;
mod sync;

use std::collections::{BTreeSet, HashMap};
use std::io;
use std::net::SocketAddr;
use std::time::Duration;

use tokio::net::UdpSocket;
use tokio::sync::mpsc;
use tokio::time::{Instant, sleep_until};

use crate::auth::{MAX_PAIR_PAYLOAD, PeerId, Role, RunId};
use crate::gossip::{ManifestHash, Rumors};
use crate::mesh::MeshPlanner;
use crate::retry::RetryKey;
use crate::sync::{EVIDENCE_BYTES_PER_SEC, ObjectId, Paced, SYNC_BYTES_PER_SEC, SyncFrame};
use crate::tls::{self, EphemeralIdentity, TlsError};

use conn::Conn;
pub use message::{Command, ConnId, Event, NodeError, Telemetry};

/// 認証に使うストリーム（クライアントが開く最初の双方向ストリーム）。
pub const AUTH_STREAM: u64 = 0;
/// クライアントが自分の告知を送るストリーム（クライアントが開く最初の単方向ストリーム）。
const CLIENT_GOSSIP_STREAM: u64 = 2;
/// サーバーが自分の告知を送るストリーム（サーバーが開く最初の単方向ストリーム）。
const SERVER_GOSSIP_STREAM: u64 = 3;
/// ストリームの優先度（小さいほど先）。認証 ＞ Gossip（9.11.5）。
const AUTH_URGENCY: u8 = 0;
const GOSSIP_URGENCY: u8 = 5;
/// 同期ストリーム（双方向）。クライアントは 4、サーバーは 1。
const CLIENT_SYNC_STREAM: u64 = 4;
const SERVER_SYNC_STREAM: u64 = 1;
/// 原本のストリーム（単方向）。クライアントは 6、サーバーは 7。
const CLIENT_EVIDENCE_STREAM: u64 = 6;
const SERVER_EVIDENCE_STREAM: u64 = 7;
const SYNC_URGENCY: u8 = 2;
const EVIDENCE_URGENCY: u8 = 7;
const SYNC_OUTBOX: usize = 32 * 1024 * 1024;
/// Anti-Entropy の定期照合（9.11.3、既定 5 分）。
const ANTI_ENTROPY_INTERVAL: Duration = Duration::from_secs(300);
const MDNS_INTERVAL: Duration = Duration::from_secs(30);
/// 認証のフレームの中身の上限（種類の 1 バイト＋証明）。
const AUTH_FRAME_MAX: usize = 1 + MAX_PAIR_PAYLOAD;
/// 同時に持つ接続の上限。LAN の端末の数に十分な値。
const MAX_CONNECTIONS: usize = 64;
/// 送るデータグラムの大きさ。
const MAX_DATAGRAM: usize = 1350;
/// 新しい接続を受け付ける Initial パケットの最小の大きさ（RFC 9000 14.1。増幅攻撃を防ぐ）。
const MIN_INITIAL: usize = 1200;
/// 送信待ちの上限：認証は数フレーム分、Gossip は相手が読まずに溜まる量の上限。
const AUTH_OUTBOX: usize = 4 * 1029 + AUTH_FRAME_MAX + 4;
const GOSSIP_OUTBOX: usize = 64 * 1024;
/// owl との通り道の容量。
const CHANNEL: usize = 256;
/// 認証の失敗で接続を閉じるときのアプリケーションのエラーコード。
const CLOSE_AUTH: u64 = 1;

/// 発見（mDNS）のしかた。
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Discovery {
    /// 不透明な組織の値（空なら発見しない）
    pub value: Vec<u8>,
    /// 自分を広告するか。すぐに止まる起動は、相手を見つけるだけにする
    pub advertise: bool,
}

/// 走っている駆動部。`commands` をすべて手放すと止まる。
#[derive(Debug)]
pub struct Node {
    /// 待ち受けているアドレス
    pub addr: SocketAddr,
    /// owl からの指示の入口
    pub commands: mpsc::Sender<Command>,
    /// owl への知らせ
    pub events: mpsc::Receiver<Event>,
}

/// ソケットを開き、使い捨ての TLS の身元を作って駆動部を始める。tokio のランタイムの中で呼ぶ。
///
/// # Errors
///
/// ソケットを開けないとき、TLS の身元・設定を作れないとき。
pub async fn start(local: PeerId, bind: SocketAddr) -> Result<Node, NodeError> {
    start_with_discovery(local, bind, Discovery::default()).await
}

/// mDNS の不透明な組織の値つきで始める。空なら発見しない。
///
/// # Errors
///
/// ソケットを開けないとき、TLS の身元・設定を作れないとき。
pub async fn start_with_discovery(
    local: PeerId,
    bind: SocketAddr,
    discovery: Discovery,
) -> Result<Node, NodeError> {
    let socket = UdpSocket::bind(bind).await?;
    let addr = socket.local_addr()?;
    let identity = EphemeralIdentity::generate()?;
    let retry_key = RetryKey::generate().map_err(TlsError::from)?;
    let mut run = [0_u8; 16];
    boring::rand::rand_bytes(&mut run).map_err(TlsError::from)?;
    let run = RunId(run);
    let (commands, inbox) = mpsc::channel(CHANNEL);
    let (outbox, events) = mpsc::channel(CHANNEL);
    let driver = Driver {
        socket,
        addr,
        local,
        run,
        server: tls::server_config(&identity)?,
        client: tls::client_config()?,
        conns: Vec::new(),
        next: 0,
        rumors: Rumors::new(local),
        retry_key,
        epoch: Instant::now(),
        retries: Vec::new(),
        pending: vec![Event::Telemetry(Telemetry::Listening { addr })],
        outbox,
        inventory: BTreeSet::new(),
        inventory_known: false,
        held_announcement: None,
        refresh: None,
        next_request: 1,
        pending_objects: HashMap::new(),
        pending_manifests: HashMap::new(),
        pending_evidence: HashMap::new(),
        discovery,
        mesh: MeshPlanner::new(),
        mdns_socket: None,
        mdns_socket_v6: None,
        last_mdns: None,
        last_anti_entropy: Instant::now(),
        objects_out: Paced::new(SYNC_BYTES_PER_SEC),
        evidence_out: Paced::new(EVIDENCE_BYTES_PER_SEC),
        evidence_inflight: 0,
    };
    drop(tokio::spawn(driver.run(inbox)));
    Ok(Node { addr, commands, events })
}

/// 駆動部の状態。
struct Driver {
    socket: UdpSocket,
    addr: SocketAddr,
    local: PeerId,
    run: RunId,
    server: quiche::Config,
    client: quiche::Config,
    // ponytail: 接続の検索は線形。LAN の端末の数（MAX_CONNECTIONS）なら十分速い
    conns: Vec<Conn>,
    next: u64,
    rumors: Rumors,
    /// Retry のトークンの鍵（起動ごとの使い捨て）と、トークンの時刻の起点
    retry_key: RetryKey,
    epoch: Instant,
    /// 送る Retry（状態を持たずに答える）
    retries: Vec<(Vec<u8>, SocketAddr)>,
    pending: Vec<Event>,
    outbox: mpsc::Sender<Event>,
    inventory: BTreeSet<ObjectId>,
    inventory_known: bool,
    /// 在庫を求め直している間の自端末の最新の告知（届いた在庫で答えられるようになってから流す。
    /// 相手に要るのは最新の番号だけなので、途中の番号は流さない）
    held_announcement: Option<(u64, ManifestHash)>,
    /// 求め直しの要求番号（同時に 1 件まで）と、その後にまた更新があったか
    refresh: Option<(u64, bool)>,
    next_request: u64,
    pending_objects: HashMap<u64, (ConnId, ObjectId)>,
    pending_manifests: HashMap<u64, ConnId>,
    pending_evidence: HashMap<u64, (ConnId, ObjectId)>,
    discovery: Discovery,
    /// Full Mesh の接続計画
    mesh: MeshPlanner,
    mdns_socket: Option<UdpSocket>,
    mdns_socket_v6: Option<UdpSocket>,
    last_mdns: Option<Instant>,
    last_anti_entropy: Instant,
    /// 帯域の上限を待つ記録（接続・優先するか・フレーム）
    objects_out: Paced<(ConnId, bool, SyncFrame)>,
    /// 帯域の上限を待つ原本の区切り
    evidence_out: Paced<(ConnId, SyncFrame)>,
    /// owl に求めてからまだ送り終えていない原本の区切りの数（待っているものを含む）
    evidence_inflight: usize,
}

/// 駆動部を起こしたもの。
enum Wake {
    Datagram(io::Result<(usize, SocketAddr)>),
    Command(Option<Command>),
    Timer,
}

impl Driver {
    async fn run(mut self, mut inbox: mpsc::Receiver<Command>) {
        let mut buf = vec![0_u8; 65535];
        while self.deliver().await {
            let deadline = self
                .conns
                .iter()
                .filter_map(|c| c.quic.timeout())
                .chain(self.objects_out.wait())
                .chain(self.evidence_out.wait())
                .min()
                .unwrap_or(Duration::from_secs(1))
                .min(Duration::from_secs(1));
            let wake = tokio::select! {
                received = self.socket.recv_from(&mut buf) => Wake::Datagram(received),
                command = inbox.recv() => Wake::Command(command),
                () = sleep_until(Instant::now() + deadline) => Wake::Timer,
            };
            match wake {
                Wake::Datagram(Ok((len, from))) => {
                    self.receive(buf.get_mut(..len).unwrap_or_default(), from);
                },
                Wake::Datagram(Err(e)) => {
                    // Windows では ICMP の到達不能がここに届く。駆動は止めない
                    self.telemetry(Telemetry::ReceiveFailed { kind: e.kind() });
                },
                Wake::Command(Some(command)) => self.command(command),
                Wake::Command(None) => return,
                Wake::Timer => self
                    .conns
                    .iter_mut()
                    .for_each(|c| c.quic.on_timeout()),
            }
            let mut heard = Vec::new();
            let mut sync = Vec::new();
            for conn in &mut self.conns {
                conn.drive(&mut self.pending, &mut heard, &mut sync);
            }
            self.gossip(heard);
            self.sync_frames(sync);
            self.periodic().await;
            self.release();
            self.flush().await;
            for gone in self.conns.extract_if(.., |c| c.quic.is_closed()) {
                // 自分から張った接続の成否を計画に返し、失敗した相手への再接続を間引く。
                if gone.role == Role::Client {
                    if gone.is_authenticated() {
                        self.mesh.succeeded(gone.remote);
                    } else {
                        self.mesh
                            .failed(gone.remote, self.epoch.elapsed());
                    }
                }
                self.pending
                    .push(Event::Telemetry(Telemetry::Closed { conn: gone.id }));
                self.pending.push(Event::Closed { conn: gone.id });
            }
        }
    }

    /// 溜まった知らせを owl に渡す。owl がいなくなったら `false`。
    async fn deliver(&mut self) -> bool {
        for event in self.pending.drain(..) {
            let delivered = match event {
                // 画面に流すだけなので、owl が受け取りきれなければ捨てる
                Event::Telemetry(_) => !matches!(
                    self.outbox.try_send(event),
                    Err(mpsc::error::TrySendError::Closed(_))
                ),
                _ => self.outbox.send(event).await.is_ok(),
            };
            if !delivered {
                return false;
            }
        }
        true
    }

    fn telemetry(&mut self, telemetry: Telemetry) {
        self.pending.push(Event::Telemetry(telemetry));
    }
}
