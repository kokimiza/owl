//! Anti-Entropy と転送のプロトコル（設計書 9.11.3・9.11.5・9.11.8）。
//!
//! 照合は暗号化オブジェクトの ID と `ObjectHash` だけで行う。ID の範囲ごとの
//! ハッシュを比べ、違う範囲だけを細かく区切って、相手にあって自分にない ID を求める。
//! hushway は中身を読めない。原本の転送は別の優先度で、帯域の上限を設ける。

mod frame;
mod pace;

use std::collections::BTreeSet;

pub use frame::SyncFrame;
pub use pace::{Paced, RateLimiter};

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

#[cfg(test)]
mod tests {
    use std::time::Duration;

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
