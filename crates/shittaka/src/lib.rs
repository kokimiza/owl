//! shittaka：OWL の探索・類似検索を担う内部コンポーネント（要件定義 8.31、DEC-041）。
//!
//! 正本は読まない。鍵も受け取らない。Haskell が正本を復号・署名検証・再生して作った
//! 最小限の検索用射影だけを、保護付きのローカル IPC で受け取る。返すのは候補の
//! 識別子・スコア・索引の鮮度だけで、会計・税務・法定保存の判断はしない。
//! 近似検索の結果は候補であり、根拠ではない。照合と表示は Haskell が行う。
//!
//! このクレートは非公開の内部コンポーネントで、hushway と同じく
//! workspace の `publish = false` を継承する。

pub mod index;
pub mod ipc;

use std::collections::HashSet;
use std::fmt;

/// 検索文書のテキストの上限（バイト）。射影は最小限に保ち、証憑の原本は渡さない。
pub const MAX_DOCUMENT_TEXT_BYTES: usize = 64 * 1024;
/// クエリのテキストの上限（バイト）。
pub const MAX_QUERY_TEXT_BYTES: usize = 4 * 1024;
/// 候補の件数の上限。
pub const MAX_LIMIT: usize = 100;
/// 識別子の上限（バイト）。
pub const MAX_ID_BYTES: usize = 128;

/// 入力の検証の失敗。入力の内容そのものは含めない（ログに平文を出さないため）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValidationError {
    /// 識別子が空である。
    EmptyId,
    /// 識別子が長すぎる。
    IdTooLong,
    /// 識別子に空白・制御文字が含まれる。
    InvalidIdCharacter,
    /// テキストが空、または空白だけである。
    EmptyText,
    /// テキストが上限を超えている。
    TextTooLong {
        /// 許容する上限（バイト）。
        max_bytes: usize,
    },
    /// テキストに制御文字が含まれる（改行・タブを除く）。
    ControlCharacter,
    /// 件数の上限が 0、または許容範囲を超えている。
    InvalidLimit,
    /// スコアが有限でない（NaN・無限大）。
    NonFiniteScore,
    /// 識別子が重複している。
    DuplicateId,
}

impl fmt::Display for ValidationError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EmptyId => f.write_str("識別子が空です"),
            Self::IdTooLong => f.write_str("識別子が長すぎます"),
            Self::InvalidIdCharacter => f.write_str("識別子に使えない文字が含まれています"),
            Self::EmptyText => f.write_str("テキストが空です"),
            Self::TextTooLong { max_bytes } => {
                write!(f, "テキストが上限（{max_bytes} バイト）を超えています")
            },
            Self::ControlCharacter => f.write_str("テキストに制御文字が含まれています"),
            Self::InvalidLimit => f.write_str("件数の上限が範囲外です"),
            Self::NonFiniteScore => f.write_str("スコアが有限ではありません"),
            Self::DuplicateId => f.write_str("識別子が重複しています"),
        }
    }
}

impl std::error::Error for ValidationError {}

/// 検索文書の識別子。Haskell 側の証憑・仕訳などの識別子を不透明な文字列として受ける。
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct DocumentId(String);

impl DocumentId {
    /// 識別子を検証して作る。
    ///
    /// # Errors
    ///
    /// 空・長すぎる・空白や制御文字を含む場合は [`ValidationError`] を返す。
    pub fn new(id: &str) -> Result<Self, ValidationError> {
        if id.trim().is_empty() {
            return Err(ValidationError::EmptyId);
        }
        if id.len() > MAX_ID_BYTES {
            return Err(ValidationError::IdTooLong);
        }
        if id
            .chars()
            .any(|c| c.is_whitespace() || c.is_control())
        {
            return Err(ValidationError::InvalidIdCharacter);
        }
        Ok(Self(id.to_owned()))
    }

    /// 識別子の文字列を返す。
    #[must_use]
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

/// 検索文書の種別。初期の検索対象の範囲は未決（要件定義 8.31 の未決事項）。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DocumentKind {
    /// 証憑の射影。
    Evidence,
    /// 仕訳の射影。
    Journal,
}

/// Haskell が作る最小限の検索用射影。正本そのものではない。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SearchDocument {
    id: DocumentId,
    kind: DocumentKind,
    text: String,
}

impl SearchDocument {
    /// 検索文書を検証して作る。
    ///
    /// # Errors
    ///
    /// テキストが空・長すぎる・制御文字を含む場合は [`ValidationError`] を返す。
    pub fn new(id: DocumentId, kind: DocumentKind, text: String) -> Result<Self, ValidationError> {
        validate_text(&text, MAX_DOCUMENT_TEXT_BYTES)?;
        Ok(Self { id, kind, text })
    }

    /// 識別子を返す。
    #[must_use]
    pub const fn id(&self) -> &DocumentId {
        &self.id
    }

    /// 種別を返す。
    #[must_use]
    pub const fn kind(&self) -> DocumentKind {
        self.kind
    }

    /// テキストを返す。
    #[must_use]
    pub fn text(&self) -> &str {
        &self.text
    }
}

/// 検索文書の列を検証する（識別子の重複を拒否する）。空の列は正当である。
///
/// # Errors
///
/// 識別子が重複している場合は [`ValidationError::DuplicateId`] を返す。
pub fn validate_documents(documents: &[SearchDocument]) -> Result<(), ValidationError> {
    let mut seen = HashSet::with_capacity(documents.len());
    for document in documents {
        if !seen.insert(document.id()) {
            return Err(ValidationError::DuplicateId);
        }
    }
    Ok(())
}

/// 探索検索のクエリ。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SearchQuery {
    text: String,
    limit: usize,
}

impl SearchQuery {
    /// クエリを検証して作る。
    ///
    /// # Errors
    ///
    /// テキストが空・長すぎる場合、件数の上限が範囲外の場合は
    /// [`ValidationError`] を返す。
    pub fn new(text: String, limit: usize) -> Result<Self, ValidationError> {
        validate_text(&text, MAX_QUERY_TEXT_BYTES)?;
        validate_limit(limit)?;
        Ok(Self { text, limit })
    }

    /// クエリのテキストを返す。
    #[must_use]
    pub fn text(&self) -> &str {
        &self.text
    }

    /// 候補の件数の上限を返す。
    #[must_use]
    pub const fn limit(&self) -> usize {
        self.limit
    }
}

/// 近似検索の候補。スコアは類似の度合いであり、会計上の根拠ではない。
#[derive(Debug, Clone, PartialEq)]
pub struct Candidate {
    id: DocumentId,
    score: f32,
}

impl Candidate {
    /// 候補を検証して作る。
    ///
    /// # Errors
    ///
    /// スコアが有限でない場合は [`ValidationError::NonFiniteScore`] を返す。
    pub fn new(id: DocumentId, score: f32) -> Result<Self, ValidationError> {
        if !score.is_finite() {
            return Err(ValidationError::NonFiniteScore);
        }
        Ok(Self { id, score })
    }

    /// 識別子を返す。
    #[must_use]
    pub const fn id(&self) -> &DocumentId {
        &self.id
    }

    /// スコアを返す。
    #[must_use]
    pub const fn score(&self) -> f32 {
        self.score
    }
}

/// 候補をスコアの降順、同点は識別子の昇順に並べ、上限まで切り取る。
/// 同じ入力に対して常に同じ順序を返す（表示の再現性のため）。
///
/// # Errors
///
/// 識別子が重複している場合、件数の上限が範囲外の場合は [`ValidationError`] を返す。
pub fn rank_candidates(
    mut candidates: Vec<Candidate>,
    limit: usize,
) -> Result<Vec<Candidate>, ValidationError> {
    validate_limit(limit)?;
    let mut seen = HashSet::with_capacity(candidates.len());
    for candidate in &candidates {
        if !seen.insert(candidate.id()) {
            return Err(ValidationError::DuplicateId);
        }
    }
    candidates.sort_by(|a, b| {
        b.score
            .total_cmp(&a.score)
            .then_with(|| a.id().cmp(b.id()))
    });
    candidates.truncate(limit);
    Ok(candidates)
}

/// 索引の状態。SQLite 索引の `IndexStatus` と同じ語彙を使う（設計書 9.13）。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IndexStatus {
    /// 索引は現在の末端まで反映済みである。
    Current,
    /// 差分を反映して現在の末端に追いついた。
    Refreshed,
    /// 索引を作り直した。
    Rebuilt,
    /// 索引を使えない。探索検索は使えず、法定検索と記帳は止めない。
    Unavailable,
}

impl IndexStatus {
    /// 索引の結果を使ってよいか。
    #[must_use]
    pub const fn is_usable(self) -> bool {
        !matches!(self, Self::Unavailable)
    }
}

fn validate_text(text: &str, max_bytes: usize) -> Result<(), ValidationError> {
    if text.trim().is_empty() {
        return Err(ValidationError::EmptyText);
    }
    if text.len() > max_bytes {
        return Err(ValidationError::TextTooLong { max_bytes });
    }
    if text
        .chars()
        .any(|c| c.is_control() && c != '\n' && c != '\t')
    {
        return Err(ValidationError::ControlCharacter);
    }
    Ok(())
}

const fn validate_limit(limit: usize) -> Result<(), ValidationError> {
    if limit == 0 || limit > MAX_LIMIT {
        return Err(ValidationError::InvalidLimit);
    }
    Ok(())
}
