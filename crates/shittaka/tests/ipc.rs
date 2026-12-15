//! owl との IPC（`proto/owl/search/v1`）：符号化の例と、対話の順序・拒否（FR-SRH-003・005・009・010）。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::BTreeMap;
use std::io::Cursor;

use prost::Message;
use shittaka::index::{Index, IndexError};
use shittaka::ipc::wire::{self, from_search, to_search};
use shittaka::ipc::{
    IpcError, MAX_MESSAGE, PROGRESS_EVERY, Request, SessionToken, decode_request, encode_hello,
    encode_progress, encode_ready, encode_rejected, encode_results, read_frame, serve, write_frame,
};
use shittaka::{Candidate, DocumentId, DocumentKind, SearchDocument, SearchQuery};

const VECTORS: &str = include_str!("../../../proto/owl/search/v1/vectors.txt");

fn unhex(hex: &str) -> Vec<u8> {
    let digits: Vec<u32> = hex
        .chars()
        .map(|c| c.to_digit(16).expect("hex"))
        .collect();
    digits
        .chunks(2)
        .map(|pair| u8::try_from(pair[0] * 16 + pair[1]).expect("a byte"))
        .collect()
}

fn vector(direction: &str, name: &str) -> Vec<u8> {
    let all: BTreeMap<(String, String), Vec<u8>> = VECTORS
        .lines()
        .filter(|line| !line.starts_with('#') && !line.trim().is_empty())
        .map(|line| {
            let parts: Vec<&str> = line.split_whitespace().collect();
            assert_eq!(parts.len(), 3, "{line}");
            ((parts[0].to_owned(), parts[1].to_owned()), unhex(parts[2]))
        })
        .collect();
    all.get(&(direction.to_owned(), name.to_owned()))
        .cloned()
        .unwrap_or_else(|| panic!("no vector {direction} {name}"))
}

fn token() -> SessionToken {
    SessionToken::from_hex("000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f")
        .expect("token")
}

fn id(s: &str) -> DocumentId {
    DocumentId::new(s).expect("id")
}

#[test]
fn fr_srh_010_owl_to_search_vectors_read_into_the_expected_requests() {
    assert_eq!(
        decode_request(&vector("owl-to-search", "document")),
        Ok(Request::Document(
            SearchDocument::new(id("e-1"), DocumentKind::Evidence, "コピー".to_owned())
                .expect("doc")
        ))
    );
    assert_eq!(
        decode_request(&vector("owl-to-search", "query")),
        Ok(Request::Query(SearchQuery::new("toner".to_owned(), 10).expect("query")))
    );
    assert_eq!(decode_request(&vector("owl-to-search", "seal")), Ok(Request::Seal));
}

#[test]
fn fr_srh_010_search_to_owl_vectors_match_the_encoding() {
    assert_eq!(encode_hello(&token()), vector("search-to-owl", "hello"));
    let candidates = [
        Candidate::new(id("e-1"), 1.5).expect("c"),
        Candidate::new(id("a"), 0.25).expect("c"),
    ];
    assert_eq!(encode_results(&candidates), vector("search-to-owl", "results"));
    assert_eq!(encode_results(&[]), vector("search-to-owl", "no-results"));
    assert_eq!(
        encode_rejected(wire::Reason::DuplicateId),
        vector("search-to-owl", "rejected-duplicate-id")
    );
    assert_eq!(encode_progress(64), vector("search-to-owl", "progress"));
    assert_eq!(encode_ready(3), vector("search-to-owl", "ready"));
    assert_eq!(encode_ready(0), vector("search-to-owl", "ready-empty"));
}

fn to_search(body: to_search::Body) -> Vec<u8> {
    wire::ToSearch { body: Some(body) }.encode_to_vec()
}

fn document(id: &str, kind: wire::Kind, text: &str) -> Vec<u8> {
    to_search(to_search::Body::Document(wire::Document {
        id: id.to_owned(),
        kind: i32::from(kind),
        text: text.to_owned(),
    }))
}

fn query(text: &str, limit: u32) -> Vec<u8> {
    to_search(to_search::Body::Query(wire::Query { text: text.to_owned(), limit }))
}

fn seal() -> Vec<u8> {
    to_search(to_search::Body::Seal(wire::Seal {}))
}

#[test]
fn fr_srh_003_requests_with_invalid_values_are_rejected_without_echoing_them() {
    let cases = [
        (document("", wire::Kind::Journal, "摘要"), wire::Reason::InvalidId),
        (document("a b", wire::Kind::Journal, "摘要"), wire::Reason::InvalidId),
        (document(&"x".repeat(129), wire::Kind::Journal, "摘要"), wire::Reason::InvalidId),
        (document("a", wire::Kind::Journal, "  "), wire::Reason::InvalidText),
        (document("a", wire::Kind::Journal, "摘\u{7}要"), wire::Reason::InvalidText),
        (
            document("a", wire::Kind::Journal, &"あ".repeat(30_000)),
            wire::Reason::InvalidText,
        ),
        (document("a", wire::Kind::Unspecified, "摘要"), wire::Reason::Malformed),
        (query("", 10), wire::Reason::InvalidText),
        (query(&"q".repeat(4097), 10), wire::Reason::InvalidText),
        (query("摘要", 0), wire::Reason::InvalidLimit),
        (query("摘要", 101), wire::Reason::InvalidLimit),
        (wire::ToSearch { body: None }.encode_to_vec(), wire::Reason::Malformed),
        (vec![0xff, 0xff], wire::Reason::Malformed),
    ];
    for (bytes, expected) in cases {
        assert_eq!(decode_request(&bytes), Err(expected));
    }
}

#[test]
fn fr_srh_003_document_kinds_are_both_accepted() {
    for (kind, expected) in [
        (wire::Kind::Evidence, DocumentKind::Evidence),
        (wire::Kind::Journal, DocumentKind::Journal),
    ] {
        match decode_request(&document("a", kind, "摘要")) {
            Ok(Request::Document(d)) => assert_eq!(d.kind(), expected),
            other => panic!("{other:?}"),
        }
    }
}

fn framed(messages: &[Vec<u8>]) -> Vec<u8> {
    let mut out = Vec::new();
    for m in messages {
        write_frame(&mut out, m).expect("frame");
    }
    out
}

/// owl 側から送った列に対し、shittaka が返した列を読む。
fn session(
    messages: &[Vec<u8>],
    create: impl FnOnce() -> Result<Index, IndexError>,
) -> (Result<(), IpcError>, Vec<from_search::Body>) {
    let mut written = Vec::new();
    let result = serve(Cursor::new(framed(messages)), &mut written, &token(), create);
    let mut reader = Cursor::new(written);
    let mut replies = Vec::new();
    while let Some(body) = read_frame(&mut reader).expect("reply") {
        replies.push(
            wire::FromSearch::decode(body.as_slice())
                .expect("decode")
                .body
                .expect("body"),
        );
    }
    (result, replies)
}

fn temp_index() -> Result<Index, IndexError> {
    let parent = std::env::temp_dir().join(format!("owl-shittaka-test-ipc-{}", std::process::id()));
    std::fs::create_dir_all(&parent).map_err(IndexError::from)?;
    Index::create_in(&parent)
}

fn result_ids(body: &from_search::Body) -> Vec<String> {
    match body {
        from_search::Body::Results(r) => r
            .candidates
            .iter()
            .map(|c| c.id.clone())
            .collect(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn fr_srh_010_session_says_hello_then_answers_each_query() {
    let (result, replies) = session(
        &[
            document("e-1", wire::Kind::Evidence, "コピー用紙 文具店"),
            document("j-1", wire::Kind::Journal, "電気料金"),
            seal(),
            query("コピー用紙", 10),
            query("電気料金", 10),
            query("zebra", 10),
        ],
        temp_index,
    );
    assert_eq!(result, Ok(()));
    assert_eq!(replies.len(), 5);
    assert!(
        matches!(&replies[0], from_search::Body::Hello(h) if h.version == 1 && h.token == (0..32).collect::<Vec<u8>>())
    );
    assert!(matches!(&replies[1], from_search::Body::Ready(r) if r.count == 2));
    assert_eq!(result_ids(&replies[2]), vec!["e-1"]);
    assert_eq!(result_ids(&replies[3]), vec!["j-1"]);
    assert_eq!(result_ids(&replies[4]), Vec::<String>::new());
}

#[test]
fn fr_srh_013_progress_is_reported_while_indexing_and_ready_after_the_seal() {
    let total = 2 * PROGRESS_EVERY + 2;
    let mut messages: Vec<Vec<u8>> = (0..total)
        .map(|n| document(&format!("j-{n}"), wire::Kind::Journal, &format!("摘要 {n}")))
        .collect();
    messages.push(seal());
    let (result, replies) = session(&messages, temp_index);
    assert_eq!(result, Ok(()));
    let after_hello: Vec<String> = replies
        .iter()
        .skip(1)
        .map(|body| match body {
            from_search::Body::Progress(p) => format!("progress {}", p.indexed),
            from_search::Body::Ready(r) => format!("ready {}", r.count),
            other => format!("{other:?}"),
        })
        .collect();
    assert_eq!(
        after_hello,
        vec![
            format!("progress {PROGRESS_EVERY}"),
            format!("progress {}", 2 * PROGRESS_EVERY),
            format!("ready {total}"),
        ]
    );
}

#[test]
fn fr_srh_013_empty_index_is_ready_with_zero_documents() {
    let (result, replies) = session(&[seal(), query("電気料金", 10)], temp_index);
    assert_eq!(result, Ok(()));
    assert!(matches!(&replies[1], from_search::Body::Ready(r) if r.count == 0));
    assert_eq!(result_ids(&replies[2]), Vec::<String>::new());
}

#[test]
fn fr_srh_013_out_of_order_messages_are_rejected() {
    let cases = [
        vec![document("a", wire::Kind::Journal, "電気料金"), query("電気料金", 10)],
        vec![seal(), document("a", wire::Kind::Journal, "電気料金")],
        vec![seal(), seal()],
    ];
    for messages in cases {
        let (result, replies) = session(&messages, temp_index);
        assert_eq!(result, Err(IpcError::Rejected(wire::Reason::Malformed)));
        assert!(
            matches!(replies.last(), Some(from_search::Body::Rejected(r)) if r.reason == i32::from(wire::Reason::Malformed))
        );
    }
}

#[test]
fn fr_srh_004_duplicate_document_is_rejected_and_the_session_ends() {
    let (result, replies) = session(
        &[
            document("a", wire::Kind::Journal, "電気料金"),
            document("a", wire::Kind::Journal, "コピー用紙"),
            query("電気料金", 10),
        ],
        temp_index,
    );
    assert_eq!(result, Err(IpcError::Rejected(wire::Reason::DuplicateId)));
    assert_eq!(replies.len(), 2, "no answer after the rejection");
    assert!(
        matches!(&replies[1], from_search::Body::Rejected(r) if r.reason == i32::from(wire::Reason::DuplicateId))
    );
}

#[test]
fn fr_srh_007_index_that_cannot_be_created_is_reported_after_hello() {
    let (result, replies) = session(&[query("電気料金", 10)], || Err(IndexError::Engine));
    assert_eq!(result, Err(IpcError::Rejected(wire::Reason::IndexFailed)));
    assert!(matches!(&replies[0], from_search::Body::Hello(_)));
    assert!(
        matches!(&replies[1], from_search::Body::Rejected(r) if r.reason == i32::from(wire::Reason::IndexFailed))
    );
}

#[test]
fn fr_srh_010_oversized_or_truncated_frames_are_refused() {
    let mut too_long = Vec::new();
    too_long.extend_from_slice(
        &u32::try_from(MAX_MESSAGE + 1)
            .expect("u32")
            .to_be_bytes(),
    );
    assert_eq!(read_frame(&mut Cursor::new(too_long)), Err(IpcError::TooLarge));
    let mut truncated = 10_u32.to_be_bytes().to_vec();
    truncated.extend_from_slice(b"abc");
    assert!(matches!(read_frame(&mut Cursor::new(truncated)), Err(IpcError::Io(_))));
    assert_eq!(read_frame(&mut Cursor::new(Vec::new())), Ok(None));
}

#[test]
fn fr_srh_010_session_token_must_be_64_hex_digits() {
    assert!(SessionToken::from_hex(&"0".repeat(64)).is_some());
    for bad in ["", "00", &"0".repeat(63), &"0".repeat(65), &"g".repeat(64)] {
        assert!(SessionToken::from_hex(bad).is_none());
    }
}
