//! Anti-Entropy と転送のプロトコル（設計書 9.11.3・9.11.5・9.11.8）。
//!
//! 照合は暗号化オブジェクトの ID と `ObjectHash` だけで行う。ID の範囲ごとの
//! ハッシュを比べ、違う範囲だけを細かく区切って、相手にあって自分にない ID を求める。
//! hushway は中身を読めない。原本の転送は別の優先度で、帯域の上限を設ける。

use std::collections::{BTreeSet, VecDeque};
use std::time::Duration;

/// オブジェクト ID（UUID の 16 バイト）。
pub type ObjectId = [u8; 16];

/// 範囲の葉で ID を列挙する上限。
pub const LEAF_IDS: usize = 32;
/// 同期フレームの上限（IPC と同じ 16 MiB）。
pub const SYNC_FRAME_MAX: usize = 16 * 1024 * 1024;
/// 原本の同時転送数の上限。
pub const MAX_EVIDENCE_TRANSFERS: usize = 2;
/// 原本の帯域の上限（バイト/秒）。利用者の操作を妨げない既定値。
pub const EVIDENCE_BYTES_PER_SEC: u64 = 1024 * 1024;
/// オブジェクト転送の帯域の上限（バイト/秒）。
pub const SYNC_BYTES_PER_SEC: u64 = 8 * 1024 * 1024;

/// ID の範囲 `[start, end)`。`end` がすべて 0 なら上限なし。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IdRange {
    /// 開始（含む）
    pub start: ObjectId,
    /// 終了（含まない）。すべて 0 は上限なし
    pub end: ObjectId,
}

impl IdRange {
    /// 全範囲。
    #[must_use]
    pub const fn all() -> Self {
        Self { start: [0; 16], end: [0; 16] }
    }

    /// 範囲に含まれるか。
    #[must_use]
    pub fn contains(&self, id: &ObjectId) -> bool {
        id >= &self.start && (self.end == [0; 16] || id < &self.end)
    }

    /// 真ん中で二つに分ける。分けられなければ `None`。
    #[must_use]
    pub fn split(&self) -> Option<(Self, Self)> {
        let start = u128::from_be_bytes(self.start);
        let end = if self.end == [0; 16] {
            u128::MAX
        } else {
            u128::from_be_bytes(self.end)
        };
        if end.saturating_sub(start) < 2 {
            return None;
        }
        let mid = start + (end - start) / 2;
        let mid = mid.to_be_bytes();
        Some((Self { start: self.start, end: mid }, Self { start: mid, end: self.end }))
    }
}

/// 範囲内の ID の集合のハッシュと件数。
#[must_use]
pub fn range_digest(ids: &BTreeSet<ObjectId>, range: IdRange) -> (u64, [u8; 32]) {
    let mut material = Vec::new();
    let mut count = 0_u64;
    for id in ids.iter().filter(|id| range.contains(id)) {
        material.extend_from_slice(id);
        count += 1;
    }
    (count, boring::sha::sha256(&material))
}

/// 範囲内の ID（葉で列挙する）。
#[must_use]
pub fn range_ids(ids: &BTreeSet<ObjectId>, range: IdRange) -> Vec<ObjectId> {
    ids.iter()
        .copied()
        .filter(|id| range.contains(id))
        .collect()
}

/// 相手にあって自分にない ID。
#[must_use]
pub fn missing(local: &BTreeSet<ObjectId>, remote: &[ObjectId]) -> Vec<ObjectId> {
    remote
        .iter()
        .copied()
        .filter(|id| !local.contains(id))
        .collect()
}

/// オブジェクトの `ObjectHash`（Envelope のバイト列全体の SHA-256）。
#[must_use]
pub fn object_hash(bytes: &[u8]) -> [u8; 32] {
    boring::sha::sha256(bytes)
}

/// 同期ストリームのフレーム。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SyncFrame {
    /// 範囲の照合を求める
    RangeQuery {
        /// 範囲
        range: IdRange,
    },
    /// 範囲の照合の答え。葉なら ID も列挙する
    RangeReply {
        /// 範囲
        range: IdRange,
        /// 件数
        count: u64,
        /// 集合のハッシュ
        hash: [u8; 32],
        /// 葉のときの ID（空なら内部の節）
        ids: Vec<ObjectId>,
    },
    /// 足りないオブジェクトを求める
    Want {
        /// オブジェクト ID
        ids: Vec<ObjectId>,
    },
    /// 暗号化オブジェクト
    Object {
        /// オブジェクト ID
        id: ObjectId,
        /// `ObjectHash`
        hash: [u8; 32],
        /// Envelope のバイト列
        bytes: Vec<u8>,
    },
    /// 求められたオブジェクトがない
    ObjectMissing {
        /// オブジェクト ID
        id: ObjectId,
    },
    /// Manifest を求める
    ManifestQuery,
    /// Manifest（seq と Envelope のバイト列）
    Manifest {
        /// seq
        seq: u64,
        /// バイト列
        bytes: Vec<u8>,
    },
    /// 原本の区切りを求める
    EvidenceQuery {
        /// 証憑 ID
        evidence: ObjectId,
        /// 位置（再開）
        offset: u64,
    },
    /// 原本の区切り（転送鍵は EEK で包装済み）
    EvidenceChunk {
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
    /// 原本を渡せない
    EvidenceRefused {
        /// 証憑 ID
        evidence: ObjectId,
        /// 理由の種類
        reason: u64,
    },
}

impl SyncFrame {
    /// 符号化する。
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        let mut out = Vec::new();
        match self {
            Self::RangeQuery { range } => {
                out.push(1);
                out.extend_from_slice(&range.start);
                out.extend_from_slice(&range.end);
            },
            Self::RangeReply { range, count, hash, ids } => {
                out.push(2);
                out.extend_from_slice(&range.start);
                out.extend_from_slice(&range.end);
                out.extend_from_slice(&count.to_be_bytes());
                out.extend_from_slice(hash);
                out.extend_from_slice(
                    &u32::try_from(ids.len())
                        .unwrap_or(u32::MAX)
                        .to_be_bytes(),
                );
                for id in ids {
                    out.extend_from_slice(id);
                }
            },
            Self::Want { ids } => {
                out.push(3);
                out.extend_from_slice(
                    &u32::try_from(ids.len())
                        .unwrap_or(u32::MAX)
                        .to_be_bytes(),
                );
                for id in ids {
                    out.extend_from_slice(id);
                }
            },
            Self::Object { id, hash, bytes } => {
                out.push(4);
                out.extend_from_slice(id);
                out.extend_from_slice(hash);
                out.extend_from_slice(bytes);
            },
            Self::ObjectMissing { id } => {
                out.push(5);
                out.extend_from_slice(id);
            },
            Self::ManifestQuery => out.push(6),
            Self::Manifest { seq, bytes } => {
                out.push(7);
                out.extend_from_slice(&seq.to_be_bytes());
                out.extend_from_slice(bytes);
            },
            Self::EvidenceQuery { evidence, offset } => {
                out.push(8);
                out.extend_from_slice(evidence);
                out.extend_from_slice(&offset.to_be_bytes());
            },
            Self::EvidenceChunk {
                evidence,
                offset,
                total,
                wrapped,
                nonce,
                ciphertext,
                hash,
            } => {
                out.push(9);
                out.extend_from_slice(evidence);
                out.extend_from_slice(&offset.to_be_bytes());
                out.extend_from_slice(&total.to_be_bytes());
                for part in [wrapped, nonce, ciphertext] {
                    out.extend_from_slice(
                        &u32::try_from(part.len())
                            .unwrap_or(u32::MAX)
                            .to_be_bytes(),
                    );
                    out.extend_from_slice(part);
                }
                out.extend_from_slice(hash);
            },
            Self::EvidenceRefused { evidence, reason } => {
                out.push(10);
                out.extend_from_slice(evidence);
                out.extend_from_slice(&reason.to_be_bytes());
            },
        }
        out
    }

    /// 復号する。定義に合わなければ `None`。
    #[must_use]
    pub fn decode(bytes: &[u8]) -> Option<Self> {
        let (&tag, rest) = bytes.split_first()?;
        let mut cursor = Cursor(rest);
        let frame = match tag {
            1 => Self::RangeQuery { range: cursor.range()? },
            2 => {
                let range = cursor.range()?;
                let count = cursor.u64()?;
                let hash = cursor.array::<32>()?;
                let ids = cursor.ids()?;
                Self::RangeReply { range, count, hash, ids }
            },
            3 => Self::Want { ids: cursor.ids()? },
            4 => {
                let id = cursor.array::<16>()?;
                let hash = cursor.array::<32>()?;
                let bytes = cursor.rest().to_vec();
                if bytes.is_empty() || object_hash(&bytes) != hash {
                    return None;
                }
                Self::Object { id, hash, bytes }
            },
            5 => Self::ObjectMissing { id: cursor.array::<16>()? },
            6 => Self::ManifestQuery,
            7 => {
                let seq = cursor.u64()?;
                Self::Manifest { seq, bytes: cursor.rest().to_vec() }
            },
            8 => Self::EvidenceQuery {
                evidence: cursor.array::<16>()?,
                offset: cursor.u64()?,
            },
            9 => {
                let evidence = cursor.array::<16>()?;
                let offset = cursor.u64()?;
                let total = cursor.u64()?;
                let wrapped = cursor.part()?;
                let nonce = cursor.part()?;
                let ciphertext = cursor.part()?;
                let hash = cursor.array::<32>()?;
                if object_hash(&ciphertext) != hash {
                    return None;
                }
                Self::EvidenceChunk {
                    evidence,
                    offset,
                    total,
                    wrapped,
                    nonce,
                    ciphertext,
                    hash,
                }
            },
            10 => Self::EvidenceRefused {
                evidence: cursor.array::<16>()?,
                reason: cursor.u64()?,
            },
            _ => return None,
        };
        Some(frame)
    }
}

struct Cursor<'a>(&'a [u8]);

impl Cursor<'_> {
    fn take(&mut self, n: usize) -> Option<&[u8]> {
        let (head, rest) = self.0.split_at_checked(n)?;
        self.0 = rest;
        Some(head)
    }

    fn array<const N: usize>(&mut self) -> Option<[u8; N]> {
        self.take(N)?.try_into().ok()
    }

    fn u64(&mut self) -> Option<u64> {
        Some(u64::from_be_bytes(self.array::<8>()?))
    }

    fn range(&mut self) -> Option<IdRange> {
        Some(IdRange { start: self.array()?, end: self.array()? })
    }

    fn ids(&mut self) -> Option<Vec<ObjectId>> {
        let count = usize::try_from(u32::from_be_bytes(self.array::<4>()?)).ok()?;
        if count > 100_000 {
            return None;
        }
        (0..count).map(|_| self.array::<16>()).collect()
    }

    fn part(&mut self) -> Option<Vec<u8>> {
        let len = usize::try_from(u32::from_be_bytes(self.array::<4>()?)).ok()?;
        Some(self.take(len)?.to_vec())
    }

    const fn rest(&mut self) -> &[u8] {
        let rest = self.0;
        self.0 = &[];
        rest
    }
}

/// 帯域の上限（トークンバケット）。原本とオブジェクト転送で別々に持つ。
#[derive(Debug)]
pub struct RateLimiter {
    rate: u64,
    tokens: u64,
    last: Duration,
}

impl RateLimiter {
    /// 1 秒あたりの上限で作る。最初は 1 秒分まで溜まっている。
    #[must_use]
    pub const fn new(bytes_per_sec: u64) -> Self {
        Self {
            rate: bytes_per_sec,
            tokens: bytes_per_sec,
            last: Duration::ZERO,
        }
    }

    /// `now`（起動からの経過）で `bytes` を送れるか。送れるなら消費する。
    /// 1 秒分より大きいものは、1 秒分が溜まれば送れる（永久に送れないものを作らない）。
    pub fn allow(&mut self, now: Duration, bytes: u64) -> bool {
        let elapsed = now.saturating_sub(self.last).as_micros();
        let refill = u64::try_from(elapsed * u128::from(self.rate) / 1_000_000).unwrap_or(u64::MAX);
        // 1 バイトにも満たない経過は、次の回に数える（細かく呼ばれても目減りしない）
        if refill > 0 {
            self.last = now;
            self.tokens = self.tokens.saturating_add(refill).min(self.rate);
        }
        let cost = self.cost(bytes);
        if cost <= self.tokens {
            self.tokens -= cost;
            true
        } else {
            false
        }
    }

    /// 次に送れるまでの待ち。
    #[must_use]
    pub fn wait(&self, bytes: u64) -> Duration {
        let short = self.cost(bytes).saturating_sub(self.tokens);
        if short == 0 {
            Duration::ZERO
        } else {
            Duration::from_millis(short * 1000 / self.rate + 1)
        }
    }

    fn cost(&self, bytes: u64) -> u64 {
        bytes.min(self.rate)
    }
}

/// 帯域の上限に従って順に送る列。上限を超えた分は捨てずに待たせる（捨てると、次の照合まで届かない）。
#[derive(Debug)]
pub struct Paced<T> {
    limiter: RateLimiter,
    waiting: VecDeque<(u64, T)>,
}

impl<T> Paced<T> {
    /// 1 秒あたりの上限で作る。
    #[must_use]
    pub const fn new(bytes_per_sec: u64) -> Self {
        Self {
            limiter: RateLimiter::new(bytes_per_sec),
            waiting: VecDeque::new(),
        }
    }

    /// 列に加える。`first` なら待っているものより先に送る。
    pub fn push(&mut self, bytes: usize, item: T, first: bool) {
        let entry = (u64::try_from(bytes).unwrap_or(u64::MAX), item);
        if first {
            self.waiting.push_front(entry);
        } else {
            self.waiting.push_back(entry);
        }
    }

    /// いま送れる先頭を取り出す。上限に達していれば `None`。
    pub fn pop(&mut self, now: Duration) -> Option<T> {
        let bytes = self.waiting.front()?.0;
        if self.limiter.allow(now, bytes) {
            self.waiting.pop_front().map(|(_, item)| item)
        } else {
            None
        }
    }

    /// 先頭を送れるまでの待ち。待っているものがなければ `None`。
    #[must_use]
    pub fn wait(&self) -> Option<Duration> {
        self.waiting
            .front()
            .map(|(bytes, _)| self.limiter.wait(*bytes))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn id(n: u8) -> ObjectId {
        let mut id = [0; 16];
        id[15] = n;
        id
    }

    #[test]
    fn range_digest_matches_only_inside() {
        let ids: BTreeSet<_> = [id(1), id(2), id(200)].into_iter().collect();
        let (count, _) = range_digest(&ids, IdRange::all());
        assert_eq!(count, 3);
        let (left, right) = IdRange::all().split().expect("split");
        assert_eq!(range_digest(&ids, left).0 + range_digest(&ids, right).0, 3);
    }

    #[test]
    fn missing_is_remote_minus_local() {
        let local: BTreeSet<_> = std::iter::once(id(1)).collect();
        assert_eq!(missing(&local, &[id(1), id(2)]), vec![id(2)]);
    }

    #[test]
    fn frames_round_trip_and_reject_bad_hash() {
        let frame = SyncFrame::Object {
            id: id(1),
            hash: object_hash(b"sealed"),
            bytes: b"sealed".to_vec(),
        };
        assert_eq!(SyncFrame::decode(&frame.encode()), Some(frame));
        let bad = SyncFrame::Object {
            id: id(1),
            hash: [0; 32],
            bytes: b"sealed".to_vec(),
        };
        assert_eq!(SyncFrame::decode(&bad.encode()), None);
        let query = SyncFrame::RangeQuery { range: IdRange::all() };
        assert_eq!(SyncFrame::decode(&query.encode()), Some(query));
    }

    #[test]
    fn rate_limiter_caps_burst() {
        let mut limiter = RateLimiter::new(1000);
        assert!(limiter.allow(Duration::ZERO, 1000));
        assert!(!limiter.allow(Duration::ZERO, 1));
        assert!(limiter.allow(Duration::from_secs(1), 1000));
    }
}
