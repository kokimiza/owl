//! 探索用の索引（Qdrant Edge の BM25 による sparse 検索。要件定義 8.31.6 の決定）。
//!
//! 索引は揮発性で、プロセスの間だけ存在する。Qdrant Edge の shard はディレクトリを要るので、
//! この利用者だけが読める一時ディレクトリ（Unix は 0700）に置き、手放すときに消す。
//! ディスクに置くのは連番の点の識別子と、トークンの鍵付きハッシュ・重みだけにする：
//!
//! * 文書の識別子・種別・テキストはメモリにだけ持ち、payload を使わない。
//! * WAL を無効にする（作り直せる派生データで、操作の記録を残す理由がない）。
//! * BM25 のトークンの番号（murmur3。辞書で逆算できる）を、起動ごとに OS の乱数で作る鍵の HMAC-SHA256（先頭 32 ビット）で写し直す。
//!   鍵はメモリにだけあるので、異常終了でディレクトリが残っても、トークンを辞書で逆算できない。
//! * 起動のたびに、持ち主のいない古い索引を消す（[`sweep_stale`]）。
//!
//! これは暗号化ではない。疎ベクトルは文書の指紋であり、トークンの数・重み・文書の長さの構造は残る。
//! 点の番号と正本の識別子の対応はメモリにだけあるので、正本を復号できない限り索引から記録を特定できないが、
//! 平文を残さないことより弱い漏洩として受容している（要件定義 8.31.6）。
//!
//! Qdrant Edge の型はこのモジュールの外に出さない（FR-SRH-011）。

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::{fs, io};

use hmac::{Hmac, KeyInit, Mac};
use qdrant_edge::bm25_embed::{EdgeBm25, EdgeBm25Config};
use qdrant_edge::{
    EdgeConfigBuilder, EdgeShard, EdgeSparseVectorParamsBuilder, Memory, Modifier, NamedQuery,
    PointId, PointInsertOperations, PointOperations, PointStructPersisted, QueryEnum,
    QueryRequestBuilder, ScoringQuery, SparseVector, TokenizerType, UpdateOperation,
    VectorInternal, VectorStructInternal, VectorStructPersisted,
};

use sha2::Sha256;
use zeroize::Zeroizing;

use crate::{Candidate, DocumentId, SearchDocument, SearchQuery, ValidationError, rank_candidates};

/// sparse ベクトルの名前（shard の中だけで使う）。
const VECTOR: &str = "bm25";

/// 索引の失敗。中身（テキスト・識別子）は含めない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IndexError {
    /// 入力が定義に合わない。
    Invalid(ValidationError),
    /// 一時ディレクトリを作れない・消せない。
    Io(io::ErrorKind),
    /// Qdrant Edge が失敗した（詳細は平文を含みうるので捨てる）。
    Engine,
}

impl From<ValidationError> for IndexError {
    fn from(error: ValidationError) -> Self {
        Self::Invalid(error)
    }
}

impl From<io::Error> for IndexError {
    fn from(error: io::Error) -> Self {
        Self::Io(error.kind())
    }
}

/// プロセスの間だけの索引。
pub struct Index {
    // 宣言の順に手放す：shard（Windows ではファイルを開いている）を先に閉じてからディレクトリを消す。
    shard: EdgeShard,
    bm25: EdgeBm25,
    /// トークンの番号を写す HMAC-SHA256（鍵は起動ごとの乱数。メモリにだけある）
    mac: Hmac<Sha256>,
    /// 点の番号（添字）ごとの文書の識別子
    documents: Vec<DocumentId>,
    seen: HashSet<DocumentId>,
    directory: SessionDirectory,
}

impl Index {
    /// OS の一時ディレクトリの下に、この索引だけのディレクトリを作る。
    ///
    /// # Errors
    ///
    /// ディレクトリを作れない、Qdrant Edge が shard を作れない場合。
    pub fn create() -> Result<Self, IndexError> {
        Self::create_in(&std::env::temp_dir())
    }

    /// `parent` の下に、この索引だけのディレクトリを作る。
    ///
    /// # Errors
    ///
    /// ディレクトリを作れない、Qdrant Edge が shard を作れない場合。
    pub fn create_in(parent: &Path) -> Result<Self, IndexError> {
        sweep_stale(parent);
        let mut key = Zeroizing::new([0_u8; 32]);
        getrandom::fill(key.as_mut_slice()).map_err(|_| IndexError::Engine)?;
        let mac = Hmac::<Sha256>::new_from_slice(key.as_slice()).map_err(|_| IndexError::Engine)?;
        let directory = SessionDirectory::create(parent)?;
        let config = EdgeConfigBuilder::new()
            .sparse_vector(
                VECTOR,
                EdgeSparseVectorParamsBuilder::new()
                    .modifier(Modifier::Idf)
                    .build(),
            )
            .payload_memory(Memory::Pinned)
            .wal_enabled(false)
            .build();
        let shard = EdgeShard::new(&directory.path, config).map_err(|_| IndexError::Engine)?;
        let bm25 = EdgeBm25::new(EdgeBm25Config {
            tokenizer: TokenizerType::Multilingual,
            ..EdgeBm25Config::default()
        })
        .map_err(|_| IndexError::Engine)?;
        Ok(Self {
            shard,
            bm25,
            mac,
            documents: Vec::new(),
            seen: HashSet::new(),
            directory,
        })
    }

    /// 索引のディレクトリ（検査のため）。
    #[must_use]
    pub fn directory(&self) -> &Path {
        &self.directory.path
    }

    /// 文書の数。
    #[must_use]
    pub const fn len(&self) -> usize {
        self.documents.len()
    }

    /// 文書がないか。
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.documents.is_empty()
    }

    /// 文書を加える。同じ識別子が既にあれば拒否する（射影は識別子ごとに一つ）。
    ///
    /// # Errors
    ///
    /// 識別子が重複している、Qdrant Edge が失敗した場合。
    pub fn add(&mut self, document: &SearchDocument) -> Result<(), IndexError> {
        if self.seen.contains(document.id()) {
            return Err(ValidationError::DuplicateId.into());
        }
        let point = u64::try_from(self.documents.len()).map_err(|_| IndexError::Engine)?;
        let vector = self.keyed(&self.bm25.embed_document(document.text()));
        let named = VectorStructInternal::Named(HashMap::from([(
            VECTOR.to_owned(),
            VectorInternal::from(vector),
        )]));
        self.shard
            .update(UpdateOperation::PointOperation(PointOperations::UpsertPoints(
                PointInsertOperations::PointsList(vec![PointStructPersisted {
                    id: PointId::NumId(point),
                    vector: VectorStructPersisted::from(named),
                    payload: None,
                }]),
            )))
            .map_err(|_| IndexError::Engine)?;
        let _new = self.seen.insert(document.id().clone());
        self.documents.push(document.id().clone());
        Ok(())
    }

    /// クエリに似た文書の候補を、スコアの降順（同点は識別子の昇順）で返す。
    ///
    /// # Errors
    ///
    /// Qdrant Edge が失敗した、知らない点を返した場合。
    pub fn search(&self, query: &SearchQuery) -> Result<Vec<Candidate>, IndexError> {
        let vector = self.keyed(&self.bm25.embed_query(query.text()));
        if vector.indices.is_empty() || self.documents.is_empty() {
            return Ok(Vec::new());
        }
        let request = QueryRequestBuilder::new(query.limit())
            .query(ScoringQuery::Vector(QueryEnum::Nearest(NamedQuery {
                query: VectorInternal::from(vector),
                using: Some(VECTOR.to_owned()),
            })))
            .build();
        let found = self
            .shard
            .query(request)
            .map_err(|_| IndexError::Engine)?;
        let candidates = found
            .into_iter()
            .map(|point| {
                let PointId::NumId(n) = point.id else {
                    return Err(IndexError::Engine);
                };
                let id = usize::try_from(n)
                    .ok()
                    .and_then(|i| self.documents.get(i))
                    .ok_or(IndexError::Engine)?;
                Ok(Candidate::new(id.clone(), point.score)?)
            })
            .collect::<Result<Vec<_>, IndexError>>()?;
        Ok(rank_candidates(candidates, query.limit())?)
    }

    /// トークンの番号をプロセスごとの鍵で写す。写した先が重なれば重みを足す（番号は昇順・一意）。
    fn keyed(&self, vector: &SparseVector) -> SparseVector {
        let mut merged = BTreeMap::new();
        for (index, value) in vector.indices.iter().zip(&vector.values) {
            let mut mac = self.mac.clone();
            mac.update(&index.to_le_bytes());
            let digest: [u8; 32] = mac.finalize().into_bytes().into();
            let [a, b, c, d, ..] = digest;
            *merged
                .entry(u32::from_le_bytes([a, b, c, d]))
                .or_insert(0.0) += value;
        }
        let (indices, values) = merged.into_iter().unzip();
        SparseVector { indices, values }
    }
}

/// 索引のディレクトリと、その持ち主が生きていることを示すロックファイルの名前の頭。
const PREFIX: &str = "shittaka-";
const LOCK: &str = ".lock";
/// ロックを取るまでのロックファイルの名前の末尾。掃除はこれを見ない（ロック前の一瞬に消されないように）。
const PENDING: &str = ".pending";

/// 索引だけのディレクトリ。生きている間はロックファイル（`<名前>.lock`）を排他ロックで持ち、
/// 手放すときにディレクトリ・ロックファイルの順に消す。
struct SessionDirectory {
    path: PathBuf,
    lock_path: PathBuf,
    // 最後に閉じる（閉じるまで、ほかのプロセスの掃除がこの索引を消さない）
    _lock: fs::File,
}

impl SessionDirectory {
    fn create(parent: &Path) -> io::Result<Self> {
        // 名前は推測されにくい値にする（同じ名前が既にあれば作らずに失敗する）。
        let mut random = [0_u8; 8];
        getrandom::fill(&mut random).map_err(|_| io::Error::other("no randomness"))?;
        let name = format!("{PREFIX}{:016x}", u64::from_le_bytes(random));
        let path = parent.join(&name);
        let lock_path = parent.join(format!("{name}{LOCK}"));
        let pending = parent.join(format!("{name}{PENDING}"));
        // ロックを先に作る：ロックのないディレクトリは、掃除が持ち主のいないものとして消す。
        // 掃除の見ない名前で作ってロックしてから、ロックファイルの名前に変える。ロックした後でしか
        // 掃除の目に触れないので、作りかけの索引が持ち主のいないものに見えることはない。
        let lock = fs::File::create_new(&pending)?;
        if let Err(e) = lock
            .try_lock()
            .map_err(io::Error::from)
            .and_then(|()| fs::rename(&pending, &lock_path))
        {
            drop(lock);
            drop(fs::remove_file(&pending));
            return Err(e);
        }
        private_directory(&path)?;
        Ok(Self { path, lock_path, _lock: lock })
    }
}

impl Drop for SessionDirectory {
    fn drop(&mut self) {
        // 消せなくても残るのは鍵付きハッシュと連番だけで、次の起動の掃除が消す。
        drop(fs::remove_dir_all(&self.path));
        drop(fs::remove_file(&self.lock_path));
    }
}

/// この利用者だけが読めるディレクトリを作る（Windows の一時ディレクトリは利用者ごとに分かれている）。
#[cfg(unix)]
fn private_directory(path: &Path) -> io::Result<()> {
    use std::os::unix::fs::DirBuilderExt;
    fs::DirBuilder::new().mode(0o700).create(path)
}

#[cfg(not(unix))]
fn private_directory(path: &Path) -> io::Result<()> {
    fs::create_dir(path)
}

/// 持ち主のいない古い索引（電源断・強制終了で残ったもの）を消す。起動のたびに行う。
/// 鍵はプロセスと一緒に消えているので古い索引はもともと読めないが、ディスクにも残さない。
/// 動いている別のセッションの索引は、ロックを取れないので消さない。
/// ロック前のロックファイル（`.pending`）は見ない。作っている途中の索引のものでありうるため。
pub fn sweep_stale(parent: &Path) {
    let Ok(entries) = fs::read_dir(parent) else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(name) = name.to_str() else {
            continue;
        };
        if !name.starts_with(PREFIX) {
            continue;
        }
        let path = entry.path();
        if let Some(stem) = name.strip_suffix(LOCK) {
            let Ok(lock) = fs::File::open(&path) else {
                continue;
            };
            if lock.try_lock().is_ok() {
                drop(fs::remove_dir_all(parent.join(stem)));
                drop(fs::remove_file(&path));
            }
        } else if entry.file_type().is_ok_and(|t| t.is_dir())
            && !parent.join(format!("{name}{LOCK}")).exists()
        {
            drop(fs::remove_dir_all(&path));
        }
    }
}
