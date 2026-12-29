//! owl への知らせの符号化（設計書 9.9.4）。

use std::io;
use std::net::{IpAddr, SocketAddr};

use zeroize::Zeroize;

use crate::auth::{RejectReason, Role};
use crate::discovery::{ScanError, ScanReport};
use crate::node::{Event, Telemetry};

use super::{SessionToken, VERSION, wire};

fn wire_address(addr: SocketAddr) -> wire::SocketAddress {
    let ip = match addr.ip() {
        IpAddr::V4(v4) => v4.octets().to_vec(),
        IpAddr::V6(v6) => v6.octets().to_vec(),
    };
    wire::SocketAddress { ip, port: u32::from(addr.port()) }
}

const fn wire_role(role: Role) -> wire::Role {
    match role {
        Role::Client => wire::Role::Client,
        Role::Server => wire::Role::Server,
    }
}

const fn wire_reason(reason: RejectReason) -> wire::RejectReason {
    match reason {
        RejectReason::ProtocolViolation => wire::RejectReason::ProtocolViolation,
        RejectReason::LocalOutOfOrder => wire::RejectReason::LocalOutOfOrder,
        RejectReason::LocalRefused => wire::RejectReason::LocalRefused,
        RejectReason::PeerRefused => wire::RejectReason::PeerRefused,
        RejectReason::LocalDeclined => wire::RejectReason::LocalDeclined,
    }
}

const fn wire_failure(kind: io::ErrorKind) -> wire::IoFailure {
    match kind {
        io::ErrorKind::NetworkDown => wire::IoFailure::NetworkDown,
        io::ErrorKind::NetworkUnreachable => wire::IoFailure::NetworkUnreachable,
        io::ErrorKind::HostUnreachable => wire::IoFailure::HostUnreachable,
        io::ErrorKind::ConnectionReset => wire::IoFailure::ConnectionReset,
        _ => wire::IoFailure::Other,
    }
}

fn from_engine(body: wire::from_engine::Body) -> Vec<u8> {
    prost::Message::encode_to_vec(&wire::FromEngine { body: Some(body) })
}

/// 接続して最初に送るメッセージ。
#[must_use]
pub fn encode_hello(token: &SessionToken) -> Vec<u8> {
    let mut hello = wire::Hello {
        version: VERSION,
        token: token.0.to_vec(),
    };
    let encoded = from_engine(wire::from_engine::Body::Hello(hello.clone()));
    hello.token.zeroize();
    encoded
}

/// 待ち受けを始められなかったことを知らせるメッセージ。
#[must_use]
pub fn encode_start_failed(failure: wire::Failure) -> Vec<u8> {
    from_engine(wire::from_engine::Body::StartFailed(wire::StartFailed {
        failure: failure.into(),
    }))
}

/// 走査の結果を owl へのメッセージ列にする。候補は分割して送り、最後に `done` を立てる。
#[must_use]
pub fn encode_scan_results(request: u64, result: &Result<ScanReport, ScanError>) -> Vec<Vec<u8>> {
    match result {
        Err(error) => vec![from_engine(wire::from_engine::Body::ScanResult(wire::ScanResult {
            request,
            candidates: Vec::new(),
            skipped: 0,
            truncated: false,
            failure: match error {
                ScanError::RootMissing => wire::ScanFailure::RootMissing,
                ScanError::RootNotDirectory => wire::ScanFailure::RootNotDirectory,
                ScanError::RootUnreadable => wire::ScanFailure::RootUnreadable,
                ScanError::InvalidLimits => wire::ScanFailure::InvalidLimits,
            }
            .into(),
            done: true,
        }))],
        Ok(report) => {
            let mut messages = Vec::new();
            let mut chunks: Vec<&[crate::discovery::Candidate]> =
                report.candidates.chunks(SCAN_CHUNK).collect();
            if chunks.is_empty() {
                chunks.push(&[]);
            }
            let last = chunks.len() - 1;
            for (index, chunk) in chunks.into_iter().enumerate() {
                let done = index == last;
                messages.push(from_engine(wire::from_engine::Body::ScanResult(wire::ScanResult {
                    request,
                    candidates: chunk
                        .iter()
                        .map(|candidate| wire::ScanCandidate {
                            locator: candidate.locator.clone(),
                            size: candidate.size,
                            partial_hash: candidate.partial_hash.to_vec(),
                            full_hash: candidate
                                .full_hash
                                .map_or_default(|hash| hash.to_vec()),
                        })
                        .collect(),
                    skipped: if done {
                        u64::try_from(report.skipped.len()).unwrap_or(u64::MAX)
                    } else {
                        0
                    },
                    truncated: done && report.truncated,
                    failure: wire::ScanFailure::Unspecified.into(),
                    done,
                })));
            }
            messages
        },
    }
}

/// 一つの `ScanResult` に載せる候補の数（メッセージの上限を守る）。
const SCAN_CHUNK: usize = 256;

/// 駆動部の知らせを owl へのメッセージにする。
#[must_use]
#[allow(clippy::too_many_lines)]
pub fn encode_event(event: &Event) -> Vec<u8> {
    use wire::from_engine::Body;
    match event {
        Event::AuthChallenge { conn, exporter, role, claimed } => {
            let mut challenge = wire::AuthChallenge {
                conn: conn.0,
                exporter: exporter.as_bytes().to_vec(),
                role: wire_role(*role).into(),
                claimed: claimed.0.to_vec(),
            };
            let encoded = from_engine(Body::AuthChallenge(challenge.clone()));
            challenge.exporter.zeroize();
            encoded
        },
        Event::PeerProof { conn, proof } => {
            from_engine(Body::PeerProof(wire::PeerProof { conn: conn.0, proof: proof.clone() }))
        },
        Event::Authenticated { conn, peer } => {
            from_engine(Body::Authenticated(wire::Authenticated {
                conn: conn.0,
                peer: peer.0.to_vec(),
            }))
        },
        Event::PairPayload { conn, payload } => from_engine(Body::PairPayload(wire::PairPayload {
            conn: conn.0,
            payload: payload.clone(),
        })),
        Event::Closed { conn } => from_engine(Body::Closed(wire::Closed { conn: conn.0 })),
        Event::ManifestAnnounced { conn, origin, seq, hash } => {
            from_engine(Body::ManifestAnnounced(wire::ManifestAnnounced {
                conn: conn.0,
                origin: origin.0.to_vec(),
                seq: *seq,
                hash: hash.as_bytes().to_vec(),
            }))
        },
        Event::InventoryRequest { request, from } => {
            from_engine(Body::InventoryRequest(wire::InventoryRequest {
                request: *request,
                from: from.map_or_else(Vec::new, |peer| peer.0.to_vec()),
            }))
        },
        Event::ObjectRequest { request, id, from } => {
            from_engine(Body::ObjectRequest(wire::ObjectRequest {
                request: *request,
                id: id.to_vec(),
                from: from.0.to_vec(),
            }))
        },
        Event::GreetingReceived { conn, from, bytes } => {
            from_engine(Body::GreetingReceived(wire::GreetingReceived {
                conn: conn.0,
                from: from.0.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::ParcelReceived { conn, from, bytes } => {
            from_engine(Body::ParcelReceived(wire::ParcelReceived {
                conn: conn.0,
                from: from.0.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::ManifestRequest { request, from } => {
            from_engine(Body::ManifestRequest(wire::ManifestRequest {
                request: *request,
                from: from.0.to_vec(),
            }))
        },
        Event::ReceivedObject { conn, from, id, hash, bytes } => {
            from_engine(Body::ReceivedObject(wire::ReceivedObject {
                conn: conn.0,
                from: from.0.to_vec(),
                id: id.to_vec(),
                hash: hash.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::ReceivedManifest { conn, from, bytes } => {
            from_engine(Body::ReceivedManifest(wire::ReceivedManifest {
                conn: conn.0,
                from: from.0.to_vec(),
                body: bytes.clone(),
            }))
        },
        Event::EvidenceRequest { request, conn, from, evidence, offset } => {
            from_engine(Body::EvidenceRequest(wire::EvidenceRequest {
                request: *request,
                conn: conn.0,
                from: from.0.to_vec(),
                evidence: evidence.to_vec(),
                offset: *offset,
            }))
        },
        Event::EvidenceChunk {
            conn,
            from,
            evidence,
            offset,
            total,
            wrapped,
            nonce,
            ciphertext,
            hash,
        } => from_engine(Body::EvidenceChunk(wire::EvidenceChunk {
            conn: conn.0,
            from: from.0.to_vec(),
            evidence: evidence.to_vec(),
            offset: *offset,
            total: *total,
            wrapped: wrapped.clone(),
            nonce: nonce.clone(),
            ciphertext: ciphertext.clone(),
            hash: hash.to_vec(),
        })),
        Event::EvidenceFailed { peer, evidence, reason } => {
            from_engine(Body::EvidenceFailed(wire::EvidenceFailed {
                peer: peer.0.to_vec(),
                evidence: evidence.to_vec(),
                reason: *reason,
            }))
        },
        Event::LeaseAnnounced { conn, from, announcement } => {
            from_engine(Body::LeaseAnnounced(wire::LeaseAnnounced {
                conn: conn.0,
                from: from.0.to_vec(),
                announcement: announcement.clone(),
            }))
        },
        Event::Telemetry(telemetry) => from_engine(Body::Telemetry(wire_telemetry(*telemetry))),
    }
}

fn wire_telemetry(telemetry: Telemetry) -> wire::Telemetry {
    use wire::TelemetryKind as Kind;
    let mut t = wire::Telemetry::default();
    let kind = match telemetry {
        Telemetry::Listening { addr } => {
            t.address = Some(wire_address(addr));
            Kind::Listening
        },
        Telemetry::Dialing { conn, to } => {
            t.conn = conn.0;
            t.address = Some(wire_address(to));
            Kind::Dialing
        },
        Telemetry::Incoming { conn, from } => {
            t.conn = conn.0;
            t.address = Some(wire_address(from));
            Kind::Incoming
        },
        Telemetry::DialFailed { to } => {
            t.address = Some(wire_address(to));
            Kind::DialFailed
        },
        Telemetry::TooManyConnections { from } => {
            t.address = Some(wire_address(from));
            Kind::TooManyConnections
        },
        Telemetry::Established { conn, role } => {
            t.conn = conn.0;
            t.role = wire_role(role).into();
            Kind::Established
        },
        Telemetry::Authenticated { conn, peer } => {
            t.conn = conn.0;
            t.peer = peer.0.to_vec();
            Kind::Authenticated
        },
        Telemetry::AuthRejected { conn, reason } => {
            t.conn = conn.0;
            t.reason = wire_reason(reason).into();
            Kind::AuthRejected
        },
        Telemetry::StreamRefused { conn, stream } => {
            t.conn = conn.0;
            t.stream = stream;
            Kind::StreamRefused
        },
        Telemetry::Closed { conn } => {
            t.conn = conn.0;
            Kind::Closed
        },
        Telemetry::Announced { seq, peers } => {
            t.seq = seq;
            t.peers = u64::try_from(peers).unwrap_or(u64::MAX);
            Kind::Announced
        },
        Telemetry::GossipHeard { conn, origin, seq } => {
            t.conn = conn.0;
            t.peer = origin.0.to_vec();
            t.seq = seq;
            Kind::GossipHeard
        },
        Telemetry::GossipRefused { conn } => {
            t.conn = conn.0;
            Kind::GossipRefused
        },
        Telemetry::StreamBlocked { conn, stream } => {
            t.conn = conn.0;
            t.stream = stream;
            Kind::StreamBlocked
        },
        Telemetry::SendFailed { kind } => {
            t.failure = wire_failure(kind).into();
            Kind::SendFailed
        },
        Telemetry::ReceiveFailed { kind } => {
            t.failure = wire_failure(kind).into();
            Kind::ReceiveFailed
        },
    };
    t.kind = kind.into();
    t
}
