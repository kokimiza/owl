//! 同期と原本のフレームの符号化（設計書 9.11.3）。

use super::{IdRange, ObjectId, object_hash};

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
    /// 記録の挨拶（中身は解釈しない）
    Greeting {
        /// 挨拶のバイト列
        bytes: Vec<u8>,
    },
    /// 記録の伝文（中身は解釈しない）
    Parcel {
        /// 伝文のバイト列
        bytes: Vec<u8>,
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
            Self::Greeting { bytes } => {
                out.push(11);
                out.extend_from_slice(bytes);
            },
            Self::Parcel { bytes } => {
                out.push(12);
                out.extend_from_slice(bytes);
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
            11 => {
                let bytes = cursor.rest().to_vec();
                if bytes.is_empty() {
                    return None;
                }
                Self::Greeting { bytes }
            },
            12 => {
                let bytes = cursor.rest().to_vec();
                if bytes.is_empty() {
                    return None;
                }
                Self::Parcel { bytes }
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
