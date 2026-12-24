//! owl との IPC（`proto/owl/search/v1/search.proto`）。
//!
//! 4 バイト（ビッグエンディアン）の長さを前置した Protocol Buffers のメッセージを、同期の入出力で交わす。
//! 接続したらまず [`wire::Hello`]（版とセッショントークン）を送り、owl からの `Document` を索引に加え、
//! `Query` に候補を返す。owl からの値はすべて信頼できない入力として確かめてから使う（FR-SRH-010）。
//! 拒否の知らせには入力の内容を含めない（FR-SRH-009）。

pub mod wire;

use std::fmt;
use std::io::{self, Read, Write};

use prost::Message;
use zeroize::Zeroize;

use crate::index::{Index, IndexError};
use crate::{DocumentId, DocumentKind, SearchDocument, SearchQuery, ValidationError};

/// プロトコルの版。
pub const VERSION: u32 = 1;
/// メッセージの最大長（バイト）。
pub const MAX_MESSAGE: usize = 16 * 1024 * 1024;
/// 索引に加えた文書がこの件数に達するごとに、進み具合を知らせる。
pub const PROGRESS_EVERY: u32 = 64;
/// セッショントークンの長さ（バイト）。
pub const TOKEN_LEN: usize = 32;

/// owl が起動のたびに作り、標準入力で渡す一回限りの値。手放すときに消す。
pub struct SessionToken([u8; TOKEN_LEN]);

impl SessionToken {
    /// 16 進の文字列（64 文字）から読む。
    #[must_use]
    pub fn from_hex(hex: &str) -> Option<Self> {
        let digits = hex.as_bytes();
        if digits.len() != 2 * TOKEN_LEN {
            return None;
        }
        let mut token = Self([0; TOKEN_LEN]);
        let (pairs, _rest) = digits.as_chunks::<2>();
        for (byte, &[high, low]) in token.0.iter_mut().zip(pairs) {
            *byte = nibble(high)? << 4 | nibble(low)?;
        }
        Some(token)
    }
}

fn nibble(digit: u8) -> Option<u8> {
    char::from(digit)
        .to_digit(16)
        .and_then(|d| u8::try_from(d).ok())
}

impl Drop for SessionToken {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl fmt::Debug for SessionToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("SessionToken(..)")
    }
}

/// IPC の失敗。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IpcError {
    /// 読み書きに失敗した
    Io(io::ErrorKind),
    /// 最大長を超えるメッセージ
    TooLarge,
    /// 拒否して終えた（理由は owl に送った）
    Rejected(wire::Reason),
}

impl fmt::Display for IpcError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(kind) => write!(f, "ipc i/o: {kind}"),
            Self::TooLarge => f.write_str("ipc message too large"),
            Self::Rejected(reason) => write!(f, "rejected: {reason:?}"),
        }
    }
}

impl std::error::Error for IpcError {}

impl From<io::Error> for IpcError {
    fn from(e: io::Error) -> Self {
        Self::Io(e.kind())
    }
}

/// owl からの指示（確かめた後の値）。
#[derive(Debug, PartialEq, Eq)]
pub enum Request {
    /// 索引に加える文書
    Document(SearchDocument),
    /// クエリ
    Query(SearchQuery),
    /// 文書を送り終えた
    Seal,
}

/// owl からのメッセージを読み、確かめる。
///
/// # Errors
///
/// 符号化・長さ・値が定義に合わないとき、拒否の理由を返す。
pub fn decode_request(bytes: &[u8]) -> Result<Request, wire::Reason> {
    use wire::to_search::Body;
    let message = wire::ToSearch::decode(bytes).map_err(|_| wire::Reason::Malformed)?;
    match message.body.ok_or(wire::Reason::Malformed)? {
        Body::Document(document) => {
            let kind = match wire::Kind::try_from(document.kind) {
                Ok(wire::Kind::Evidence) => DocumentKind::Evidence,
                Ok(wire::Kind::Journal) => DocumentKind::Journal,
                _ => return Err(wire::Reason::Malformed),
            };
            let id = DocumentId::new(&document.id).map_err(reason)?;
            SearchDocument::new(id, kind, document.text)
                .map(Request::Document)
                .map_err(reason)
        },
        Body::Query(query) => {
            let limit = usize::try_from(query.limit).map_err(|_| wire::Reason::InvalidLimit)?;
            SearchQuery::new(query.text, limit)
                .map(Request::Query)
                .map_err(reason)
        },
        Body::Seal(wire::Seal {}) => Ok(Request::Seal),
    }
}

/// 検証の失敗を、送ってよい理由にする。
#[must_use]
pub const fn reason(error: ValidationError) -> wire::Reason {
    match error {
        ValidationError::EmptyId
        | ValidationError::IdTooLong
        | ValidationError::InvalidIdCharacter => wire::Reason::InvalidId,
        ValidationError::EmptyText
        | ValidationError::TextTooLong { .. }
        | ValidationError::ControlCharacter => wire::Reason::InvalidText,
        ValidationError::InvalidLimit => wire::Reason::InvalidLimit,
        ValidationError::DuplicateId => wire::Reason::DuplicateId,
        ValidationError::NonFiniteScore => wire::Reason::IndexFailed,
    }
}

fn from_search(body: wire::from_search::Body) -> Vec<u8> {
    wire::FromSearch { body: Some(body) }.encode_to_vec()
}

/// 接続して最初に送るメッセージ。
#[must_use]
pub fn encode_hello(token: &SessionToken) -> Vec<u8> {
    let mut hello = wire::Hello {
        version: VERSION,
        token: token.0.to_vec(),
    };
    let encoded = from_search(wire::from_search::Body::Hello(hello.clone()));
    hello.token.zeroize();
    encoded
}

/// 候補の知らせ。
#[must_use]
pub fn encode_results(candidates: &[crate::Candidate]) -> Vec<u8> {
    from_search(wire::from_search::Body::Results(wire::Results {
        candidates: candidates
            .iter()
            .map(|c| wire::Candidate {
                id: c.id().as_str().to_owned(),
                score: c.score(),
            })
            .collect(),
    }))
}

/// 索引に加えた件数の知らせ。
#[must_use]
pub fn encode_progress(indexed: u32) -> Vec<u8> {
    from_search(wire::from_search::Body::Progress(wire::Progress { indexed }))
}

/// 準備ができた知らせ（索引の件数）。
#[must_use]
pub fn encode_ready(count: u32) -> Vec<u8> {
    from_search(wire::from_search::Body::Ready(wire::Ready { count }))
}

/// 拒否の知らせ。
#[must_use]
pub fn encode_rejected(reason: wire::Reason) -> Vec<u8> {
    from_search(wire::from_search::Body::Rejected(wire::Rejected { reason: i32::from(reason) }))
}

/// 長さを前置した 1 通を読む。口が閉じていれば `None`。
///
/// # Errors
///
/// 読み書きの失敗、最大長を超える長さ。
pub fn read_frame(reader: &mut impl Read) -> Result<Option<Vec<u8>>, IpcError> {
    let mut length = [0; 4];
    match reader.read_exact(&mut length) {
        Ok(()) => {},
        Err(e) if e.kind() == io::ErrorKind::UnexpectedEof => return Ok(None),
        Err(e) => return Err(e.into()),
    }
    let length = usize::try_from(u32::from_be_bytes(length)).map_err(|_| IpcError::TooLarge)?;
    if length > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    let mut body = vec![0; length];
    reader.read_exact(&mut body)?;
    Ok(Some(body))
}

/// 長さを前置して 1 通を書く。
///
/// # Errors
///
/// 書けない、最大長を超える。
pub fn write_frame(writer: &mut impl Write, body: &[u8]) -> Result<(), IpcError> {
    let length = u32::try_from(body.len()).map_err(|_| IpcError::TooLarge)?;
    if body.len() > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    writer.write_all(&length.to_be_bytes())?;
    writer.write_all(body)?;
    writer.flush()?;
    Ok(())
}

/// owl との対話を、口が閉じるまで続ける。索引は `create` で作り、終わると消える。
///
/// 文書を受け取る間は [`PROGRESS_EVERY`] 件ごとに進み具合を知らせ、`Seal` を受けたら準備完了を返す。
/// それより後に `Query` に答える。順序に合わないメッセージは `Malformed` として拒否する。
///
/// # Errors
///
/// 読み書きの失敗。拒否したとき（理由は owl に送ってから返す）。
pub fn serve(
    mut reader: impl Read,
    mut writer: impl Write,
    token: &SessionToken,
    create: impl FnOnce() -> Result<Index, IndexError>,
) -> Result<(), IpcError> {
    write_frame(&mut writer, &encode_hello(token))?;
    let Ok(mut index) = create() else {
        return reject(&mut writer, wire::Reason::IndexFailed);
    };
    let mut sealed = false;
    while let Some(body) = read_frame(&mut reader)? {
        match (sealed, decode_request(&body)) {
            (false, Ok(Request::Document(document))) => {
                if let Err(error) = index.add(&document) {
                    return reject(&mut writer, index_reason(error));
                }
                let indexed = indexed(&index)?;
                if indexed % PROGRESS_EVERY == 0 {
                    write_frame(&mut writer, &encode_progress(indexed))?;
                }
            },
            (false, Ok(Request::Seal)) => {
                sealed = true;
                write_frame(&mut writer, &encode_ready(indexed(&index)?))?;
            },
            (true, Ok(Request::Query(query))) => match index.search(&query) {
                Ok(candidates) => write_frame(&mut writer, &encode_results(&candidates))?,
                Err(error) => return reject(&mut writer, index_reason(error)),
            },
            (_, Ok(_)) => return reject(&mut writer, wire::Reason::Malformed),
            (_, Err(why)) => return reject(&mut writer, why),
        }
    }
    Ok(())
}

fn indexed(index: &Index) -> Result<u32, IpcError> {
    u32::try_from(index.len()).map_err(|_| IpcError::TooLarge)
}

const fn index_reason(error: IndexError) -> wire::Reason {
    match error {
        IndexError::Invalid(error) => reason(error),
        IndexError::Io(_) | IndexError::Engine => wire::Reason::IndexFailed,
    }
}

fn reject(writer: &mut impl Write, why: wire::Reason) -> Result<(), IpcError> {
    write_frame(writer, &encode_rejected(why))?;
    Err(IpcError::Rejected(why))
}
