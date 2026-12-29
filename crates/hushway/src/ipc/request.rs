//! owl からの指示を読み、値を確かめる（NFR-SEC-014）。

use std::net::{IpAddr, SocketAddr};

use crate::auth::{MAX_PAIR_PAYLOAD, MAX_PROOF, PeerId};
use crate::discovery::{HashMode, ScanLimits};
use crate::gossip::{MAX_LEASE_ANNOUNCEMENT, ManifestHash};
use crate::node::{Command, ConnId, Discovery};
use crate::sync::ObjectId;

use super::{IpcError, wire};

/// owl からの指示（確かめた後の値）。
#[derive(Debug, PartialEq, Eq)]
pub enum Request {
    /// 待ち受けを始める（最初に一度だけ）
    Start {
        /// 自端末の Peer ID
        peer: PeerId,
        /// 待ち受けるアドレス
        listen: SocketAddr,
        /// 発見のしかた
        discovery: Discovery,
    },
    /// 駆動部への指示
    Command(NodeCommand),
    /// 保存先のファイル探索（駆動部ではなく走査のスレッドで実行する。6.21.5）
    Scan {
        /// 要求番号
        request: u64,
        /// 保存先のフォルダ
        root: std::path::PathBuf,
        /// 上限
        limits: ScanLimits,
        /// ハッシュの読み方
        mode: HashMode,
    },
}

/// 駆動部への指示（[`Command`] の比較できる写し）。
#[derive(Debug, PartialEq, Eq)]
pub enum NodeCommand {
    /// 相手に接続する
    Connect(SocketAddr),
    /// owl が作った証明
    AuthProof {
        /// 接続
        conn: ConnId,
        /// 証明
        proof: Vec<u8>,
    },
    /// 証明できないので断る
    Decline {
        /// 接続
        conn: ConnId,
    },
    /// 相手の証明に対する判定
    PeerVerdict {
        /// 接続
        conn: ConnId,
        /// 受け入れるか
        accepted: bool,
    },
    /// 認証の後にペアリングの受け渡しを送る
    PairPayload {
        /// 接続
        conn: ConnId,
        /// 受け渡す値
        payload: Vec<u8>,
    },
    /// 自端末の Manifest の告知
    Announce {
        /// Manifest の番号
        seq: u64,
        /// Manifest の `ObjectHash`
        hash: ManifestHash,
    },
    /// 在庫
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
        /// バイト列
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
    /// 今すぐ照合する
    SyncNow {
        /// 接続（None はすべて）
        conn: Option<ConnId>,
    },
    /// 記録の挨拶を相手へ送る
    SendGreeting {
        /// 接続
        conn: ConnId,
        /// 挨拶のバイト列
        bytes: Vec<u8>,
    },
    /// 記録の伝文を相手へ送る
    SendParcel {
        /// 接続
        conn: ConnId,
        /// 伝文のバイト列
        bytes: Vec<u8>,
    },
    /// 相手との接続を切る
    Disconnect {
        /// 接続
        conn: ConnId,
    },
    /// その端末との接続をすべて切る
    DisconnectPeer {
        /// 相手の端末
        peer: PeerId,
    },
    /// Discovery Lease の告知（中身は解釈しない。6.21.5）
    AnnounceLease {
        /// owl が署名した告知のバイト列
        announcement: Vec<u8>,
    },
}

impl From<NodeCommand> for Command {
    fn from(command: NodeCommand) -> Self {
        match command {
            NodeCommand::Connect(to) => Self::Connect(to),
            NodeCommand::AuthProof { conn, proof } => Self::AuthProof { conn, proof },
            NodeCommand::Decline { conn } => Self::Decline { conn },
            NodeCommand::PeerVerdict { conn, accepted } => Self::PeerVerdict { conn, accepted },
            NodeCommand::PairPayload { conn, payload } => Self::PairPayload { conn, payload },
            NodeCommand::Announce { seq, hash } => Self::Announce { seq, hash },
            NodeCommand::Inventory { request, ids } => Self::Inventory { request, ids },
            NodeCommand::ObjectData { request, id, bytes, priority } => {
                Self::ObjectData { request, id, bytes, priority }
            },
            NodeCommand::ObjectMissing { request, id } => Self::ObjectMissing { request, id },
            NodeCommand::ManifestData { request, seq, bytes } => {
                Self::ManifestData { request, seq, bytes }
            },
            NodeCommand::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            } => Self::EvidenceData {
                request,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            },
            NodeCommand::EvidenceRefused { request, reason } => {
                Self::EvidenceRefused { request, reason }
            },
            NodeCommand::FetchEvidence { peer, evidence, offset } => {
                Self::FetchEvidence { peer, evidence, offset }
            },
            NodeCommand::SyncNow { conn } => Self::SyncNow { conn },
            NodeCommand::SendGreeting { conn, bytes } => Self::SendGreeting { conn, bytes },
            NodeCommand::SendParcel { conn, bytes } => Self::SendParcel { conn, bytes },
            NodeCommand::Disconnect { conn } => Self::Disconnect { conn },
            NodeCommand::DisconnectPeer { peer } => Self::DisconnectPeer { peer },
            NodeCommand::AnnounceLease { announcement } => Self::AnnounceLease { announcement },
        }
    }
}

/// 走査の要求を読み、確かめる（フォルダの形と上限の範囲）。
fn decode_scan(scan: wire::ScanStorage) -> Result<Request, IpcError> {
    if scan.root.is_empty() || scan.root.len() > 4096 || scan.root.contains('\0') {
        return Err(IpcError::Malformed);
    }
    Ok(Request::Scan {
        request: scan.request,
        root: std::path::PathBuf::from(scan.root),
        limits: ScanLimits {
            max_entries: usize::try_from(scan.max_entries).map_err(|_| IpcError::Malformed)?,
            max_depth: usize::try_from(scan.max_depth).map_err(|_| IpcError::Malformed)?,
            max_file_bytes: scan.max_file_bytes,
        },
        mode: if scan.full_hash {
            HashMode::Full
        } else {
            HashMode::Partial
        },
    })
}

/// owl からのメッセージを読み、確かめる。
///
/// # Errors
///
/// 符号化・長さ・識別子・値が定義に合わないとき。
pub fn decode_request(bytes: &[u8]) -> Result<Request, IpcError> {
    use wire::to_engine::Body;
    let message =
        <wire::ToEngine as prost::Message>::decode(bytes).map_err(|_| IpcError::Malformed)?;
    let command = match message.body.ok_or(IpcError::Malformed)? {
        Body::Start(start) => {
            if !(start.discovery.is_empty() || start.discovery.len() == 32) {
                return Err(IpcError::Malformed);
            }
            return Ok(Request::Start {
                peer: peer_id(&start.peer_id)?,
                listen: socket_addr(start.listen.as_ref())?,
                discovery: Discovery {
                    advertise: !start.discovery.is_empty() && !start.browse_only,
                    value: start.discovery,
                },
            });
        },
        Body::Connect(connect) => NodeCommand::Connect(socket_addr(connect.to.as_ref())?),
        Body::AuthProof(proof) if proof.proof.len() <= MAX_PROOF => NodeCommand::AuthProof {
            conn: ConnId(proof.conn),
            proof: proof.proof,
        },
        Body::AuthDecline(decline) => NodeCommand::Decline { conn: ConnId(decline.conn) },
        Body::PeerVerdict(verdict) => NodeCommand::PeerVerdict {
            conn: ConnId(verdict.conn),
            accepted: verdict.accepted,
        },
        Body::PairPayload(pair) if pair.payload.len() <= MAX_PAIR_PAYLOAD => {
            NodeCommand::PairPayload {
                conn: ConnId(pair.conn),
                payload: pair.payload,
            }
        },
        Body::Announce(announce) => NodeCommand::Announce {
            seq: announce.seq,
            hash: ManifestHash::new(announce.hash).ok_or(IpcError::Malformed)?,
        },
        Body::Inventory(inventory) if inventory.ids.len() % 16 == 0 => NodeCommand::Inventory {
            request: inventory.request,
            ids: inventory.ids.as_chunks::<16>().0.to_vec(),
        },
        Body::ObjectData(object) => NodeCommand::ObjectData {
            request: object.request,
            id: object_id(&object.id)?,
            bytes: object.body,
            priority: object.priority,
        },
        Body::ObjectMissing(missing) => NodeCommand::ObjectMissing {
            request: missing.request,
            id: object_id(&missing.id)?,
        },
        Body::ManifestData(manifest) => NodeCommand::ManifestData {
            request: manifest.request,
            seq: manifest.seq,
            bytes: manifest.body,
        },
        Body::EvidenceData(evidence) => return evidence_data(evidence),
        Body::EvidenceRefused(refused) => NodeCommand::EvidenceRefused {
            request: refused.request,
            reason: refused.reason,
        },
        Body::FetchEvidence(fetch) => NodeCommand::FetchEvidence {
            peer: peer_id(&fetch.peer)?,
            evidence: object_id(&fetch.evidence)?,
            offset: fetch.offset,
        },
        Body::SyncNow(sync) => NodeCommand::SyncNow {
            conn: (sync.conn != 0).then_some(ConnId(sync.conn)),
        },
        Body::LeaseAnnounce(lease)
            if !lease.announcement.is_empty()
                && lease.announcement.len() <= MAX_LEASE_ANNOUNCEMENT =>
        {
            NodeCommand::AnnounceLease { announcement: lease.announcement }
        },
        Body::SendGreeting(g) => return carried(g.conn, g.body, true),
        Body::SendParcel(p) => return carried(p.conn, p.body, false),
        Body::Disconnect(d) => NodeCommand::Disconnect { conn: ConnId(d.conn) },
        Body::DisconnectPeer(d) => NodeCommand::DisconnectPeer { peer: peer_id(&d.peer)? },
        Body::ScanStorage(scan) => return decode_scan(scan),
        Body::AuthProof(_) | Body::PairPayload(_) | Body::Inventory(_) | Body::LeaseAnnounce(_) => {
            return Err(IpcError::Malformed);
        },
    };
    Ok(Request::Command(command))
}

/// 挨拶と伝文。中身は解釈せず、空のものは受け付けない。
fn evidence_data(evidence: wire::EvidenceData) -> Result<Request, IpcError> {
    if evidence.wrapped.len() > 4096 || evidence.nonce.len() > 64 {
        return Err(IpcError::Malformed);
    }
    Ok(Request::Command(NodeCommand::EvidenceData {
        request: evidence.request,
        offset: evidence.offset,
        total: evidence.total,
        wrapped: evidence.wrapped,
        nonce: evidence.nonce,
        ciphertext: evidence.ciphertext,
        hash: hash32(&evidence.hash)?,
    }))
}

fn carried(conn: u64, bytes: Vec<u8>, greeting: bool) -> Result<Request, IpcError> {
    if bytes.is_empty() {
        return Err(IpcError::Malformed);
    }
    let command = if greeting {
        NodeCommand::SendGreeting { conn: ConnId(conn), bytes }
    } else {
        NodeCommand::SendParcel { conn: ConnId(conn), bytes }
    };
    Ok(Request::Command(command))
}

fn object_id(bytes: &[u8]) -> Result<ObjectId, IpcError> {
    <[u8; 16]>::try_from(bytes).map_err(|_| IpcError::Malformed)
}

fn hash32(bytes: &[u8]) -> Result<[u8; 32], IpcError> {
    <[u8; 32]>::try_from(bytes).map_err(|_| IpcError::Malformed)
}

fn peer_id(bytes: &[u8]) -> Result<PeerId, IpcError> {
    <[u8; 16]>::try_from(bytes)
        .map(PeerId)
        .map_err(|_| IpcError::Malformed)
}

fn socket_addr(address: Option<&wire::SocketAddress>) -> Result<SocketAddr, IpcError> {
    let address = address.ok_or(IpcError::Malformed)?;
    let ip = match address.ip.len() {
        4 => <[u8; 4]>::try_from(&address.ip[..]).map(IpAddr::from),
        16 => <[u8; 16]>::try_from(&address.ip[..]).map(IpAddr::from),
        _ => return Err(IpcError::Malformed),
    }
    .map_err(|_| IpcError::Malformed)?;
    let port = u16::try_from(address.port).map_err(|_| IpcError::Malformed)?;
    Ok(SocketAddr::new(ip, port))
}
