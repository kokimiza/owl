//! owl とのやり取りの型：指示・知らせ・通信の様子（設計書 9.9.4）。

use std::fmt;
use std::io;
use std::net::SocketAddr;

use crate::auth::{PeerId, RejectReason, Role};
use crate::exporter::Exporter;
use crate::gossip::ManifestHash;
use crate::sync::ObjectId;
use crate::tls::TlsError;

/// この端末の中での接続の番号（QUIC の接続 ID とは別の、外に出してよい値）。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ConnId(pub u64);

/// owl から駆動部への指示。
#[derive(Debug)]
pub enum Command {
    /// 相手に接続する
    Connect(SocketAddr),
    /// owl が作った証明
    AuthProof {
        /// 接続
        conn: ConnId,
        /// 証明
        proof: Vec<u8>,
    },
    /// owl がこの端末を証明できないので認証を断る（接続を切る）
    Decline {
        /// 接続
        conn: ConnId,
    },
    /// 相手の証明に対する owl の判定
    PeerVerdict {
        /// 接続
        conn: ConnId,
        /// 受け入れるか
        accepted: bool,
    },
    /// 認証の後にペアリングの受け渡しを送る（9.10.3）
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡す値（中身は解釈しない）
        payload: Vec<u8>,
    },
    /// 自端末の Manifest が更新された。認証済みの端末に告知する（9.11.2）
    Announce {
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// 在庫（Anti-Entropy の照合対象）
    Inventory {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        ids: Vec<ObjectId>,
    },
    /// 転送する暗号化オブジェクト
    ObjectData {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
        /// バイト列
        bytes: Vec<u8>,
        /// 構成員の変更・鍵の更新を含む Tx か（9.11.5）
        priority: bool,
    },
    /// 求められたオブジェクトがない
    ObjectMissing {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
    },
    /// 自端末の Manifest
    ManifestData {
        /// 要求番号
        request: u64,
        /// seq
        seq: u64,
        /// バイト列（空ならまだない）
        bytes: Vec<u8>,
    },
    /// 原本の区切り
    EvidenceData {
        /// 要求番号
        request: u64,
        /// 位置
        offset: u64,
        /// 全体
        total: u64,
        /// 包装した転送鍵
        wrapped: Vec<u8>,
        /// nonce
        nonce: Vec<u8>,
        /// 暗号文
        ciphertext: Vec<u8>,
        /// `ChunkHash`
        hash: [u8; 32],
    },
    /// 原本を渡せない
    EvidenceRefused {
        /// 要求番号
        request: u64,
        /// 理由の種類
        reason: u64,
    },
    /// 原本の取得を求める
    FetchEvidence {
        /// 相手の端末
        peer: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 再開位置
        offset: u64,
    },
    /// Discovery Lease の告知を認証済みの端末へ送る（中身は解釈しない。6.21.5）
    AnnounceLease {
        /// owl が署名した告知のバイト列
        announcement: Vec<u8>,
    },
    /// 記録の挨拶を相手へ送る（中身は解釈しない）
    SendGreeting {
        /// 接続
        conn: ConnId,
        /// 挨拶のバイト列
        bytes: Vec<u8>,
    },
    /// 記録の伝文を相手へ送る（中身は解釈しない）
    SendParcel {
        /// 接続
        conn: ConnId,
        /// 伝文のバイト列
        bytes: Vec<u8>,
    },
    /// 相手との接続を切る（失効した相手など）
    Disconnect {
        /// 接続
        conn: ConnId,
    },
    /// その端末との接続をすべて切る
    DisconnectPeer {
        /// 相手の端末
        peer: PeerId,
    },
    /// 今すぐ照合する（接続番号。`None` は認証済みのすべて）
    SyncNow {
        /// 接続
        conn: Option<ConnId>,
    },
}

/// 駆動部から owl への知らせ。
#[derive(Debug)]
pub enum Event {
    /// 証明を求める
    AuthChallenge {
        /// 接続
        conn: ConnId,
        /// この接続の Exporter の値
        exporter: Exporter,
        /// この接続での自分の役割
        role: Role,
        /// 相手が名乗る Peer ID
        claimed: PeerId,
    },
    /// 相手の証明を判定してほしい
    PeerProof {
        /// 接続
        conn: ConnId,
        /// 相手の証明
        proof: Vec<u8>,
    },
    /// 双方が受け入れた
    Authenticated {
        /// 接続
        conn: ConnId,
        /// 相手
        peer: PeerId,
    },
    /// 認証の後にペアリングの受け渡しが届いた（9.10.3）
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡された値（中身は解釈しない）
        payload: Vec<u8>,
    },
    /// 接続が閉じた
    Closed {
        /// 接続
        conn: ConnId,
    },
    /// 他の端末の Manifest の更新を告知された。同期の要否は owl が決める（9.11.2）
    ManifestAnnounced {
        /// 告知を届けた接続
        conn: ConnId,
        /// Manifest を更新した端末
        origin: PeerId,
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// Discovery Lease の告知が届いた（検証は owl が行う）
    LeaseAnnounced {
        /// 接続
        conn: ConnId,
        /// 送ってきた端末
        from: PeerId,
        /// 告知のバイト列（中身は解釈しない）
        announcement: Vec<u8>,
    },
    /// 在庫がほしい
    InventoryRequest {
        /// 要求番号
        request: u64,
        /// 照合を始めた端末（自端末の更新なら `None`）
        from: Option<PeerId>,
    },
    /// オブジェクトがほしい
    ObjectRequest {
        /// 要求番号
        request: u64,
        /// オブジェクト ID
        id: ObjectId,
        /// 求めた端末
        from: PeerId,
    },
    /// 記録の挨拶が届いた
    GreetingReceived {
        /// 接続
        conn: ConnId,
        /// 送ってきた端末
        from: PeerId,
        /// 挨拶のバイト列
        bytes: Vec<u8>,
    },
    /// 記録の伝文が届いた
    ParcelReceived {
        /// 接続
        conn: ConnId,
        /// 送ってきた端末
        from: PeerId,
        /// 伝文のバイト列
        bytes: Vec<u8>,
    },
    /// 自端末の Manifest がほしい
    ManifestRequest {
        /// 要求番号
        request: u64,
        /// 求めた端末
        from: PeerId,
    },
    /// 暗号化オブジェクトを受け取った
    ReceivedObject {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// オブジェクト ID
        id: ObjectId,
        /// `ObjectHash`
        hash: [u8; 32],
        /// バイト列
        bytes: Vec<u8>,
    },
    /// Manifest を受け取った
    ReceivedManifest {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// バイト列
        bytes: Vec<u8>,
    },
    /// 原本の区切りを求められた
    EvidenceRequest {
        /// 要求番号
        request: u64,
        /// 接続
        conn: ConnId,
        /// 要求した端末
        from: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 位置
        offset: u64,
    },
    /// 原本の区切りを受け取った
    EvidenceChunk {
        /// 接続
        conn: ConnId,
        /// 送った端末
        from: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 位置
        offset: u64,
        /// 全体
        total: u64,
        /// 包装した転送鍵
        wrapped: Vec<u8>,
        /// nonce
        nonce: Vec<u8>,
        /// 暗号文
        ciphertext: Vec<u8>,
        /// `ChunkHash`
        hash: [u8; 32],
    },
    /// 原本を取得できなかった
    EvidenceFailed {
        /// 相手の端末
        peer: PeerId,
        /// 証憑 ID
        evidence: ObjectId,
        /// 理由の種類
        reason: u64,
    },
    /// 通信の様子（揮発性）
    Telemetry(Telemetry),
}

/// 通信の様子。owl の画面に流すためのもので、保存しない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Telemetry {
    /// 待受を始めた
    Listening {
        /// 待ち受けるアドレス
        addr: SocketAddr,
    },
    /// 接続を始めた
    Dialing {
        /// 接続
        conn: ConnId,
        /// 相手のアドレス
        to: SocketAddr,
    },
    /// 接続を受け付けた
    Incoming {
        /// 接続
        conn: ConnId,
        /// 相手のアドレス
        from: SocketAddr,
    },
    /// 接続を始められなかった
    DialFailed {
        /// 相手のアドレス
        to: SocketAddr,
    },
    /// 接続の数が上限に達しているので受け付けなかった
    TooManyConnections {
        /// 相手のアドレス
        from: SocketAddr,
    },
    /// QUIC と TLS のハンドシェイクが終わった
    Established {
        /// 接続
        conn: ConnId,
        /// 役割
        role: Role,
    },
    /// 認証が済んだ
    Authenticated {
        /// 接続
        conn: ConnId,
        /// 相手
        peer: PeerId,
    },
    /// 認証を拒否した、または拒否された
    AuthRejected {
        /// 接続
        conn: ConnId,
        /// 理由の種類
        reason: RejectReason,
    },
    /// 認証の前に他のストリームが使われたので接続を切った
    StreamRefused {
        /// 接続
        conn: ConnId,
        /// ストリーム
        stream: u64,
    },
    /// 接続が閉じた
    Closed {
        /// 接続
        conn: ConnId,
    },
    /// 自端末の Manifest の更新を告知した
    Announced {
        /// Manifest の番号
        seq: u64,
        /// 直接知らせた端末の数
        peers: usize,
    },
    /// 他の端末の Manifest の更新を告知された
    GossipHeard {
        /// 告知を届けた接続
        conn: ConnId,
        /// Manifest を更新した端末
        origin: PeerId,
        /// Manifest の番号
        seq: u64,
    },
    /// 読めない告知が届いたので接続を切った
    GossipRefused {
        /// 接続
        conn: ConnId,
    },
    /// ストリームの窓に収まらず送れなかったので接続を切った（相手が読まない）
    StreamBlocked {
        /// 接続
        conn: ConnId,
        /// ストリーム
        stream: u64,
    },
    /// データグラムを送れなかった（LAN から外れたときなど）
    SendFailed {
        /// 失敗の種類
        kind: io::ErrorKind,
    },
    /// データグラムを受け取れなかった
    ReceiveFailed {
        /// 失敗の種類
        kind: io::ErrorKind,
    },
}

/// 駆動部を始められない。
#[derive(Debug)]
pub enum NodeError {
    /// ソケットを開けなかった
    Io(io::Error),
    /// TLS の身元・設定を作れなかった
    Tls(TlsError),
}

impl fmt::Display for NodeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "socket: {e}"),
            Self::Tls(e) => write!(f, "{e}"),
        }
    }
}

impl std::error::Error for NodeError {}

impl From<io::Error> for NodeError {
    fn from(e: io::Error) -> Self {
        Self::Io(e)
    }
}

impl From<TlsError> for NodeError {
    fn from(e: TlsError) -> Self {
        Self::Tls(e)
    }
}
