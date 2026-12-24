//! shittaka の IPC 境界になる中核型の検証（要件定義 8.31、DEC-041）。
//!
//! テスト名には要件 ID を含める（CLAUDE.md 8）。異常系を厚くする。

use shittaka::{
    Candidate, DocumentId, DocumentKind, IndexStatus, MAX_DOCUMENT_TEXT_BYTES, MAX_LIMIT,
    MAX_QUERY_TEXT_BYTES, SearchDocument, SearchQuery, ValidationError, rank_candidates,
    validate_documents,
};

fn doc(id: &str, text: &str) -> Result<SearchDocument, ValidationError> {
    SearchDocument::new(DocumentId::new(id)?, DocumentKind::Evidence, text.to_owned())
}

#[test]
fn fr_srh_003_document_accepts_minimal_projection() {
    let document = doc("0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0", "会議費 取引先A")
        .expect("正当な射影は受理する");
    assert_eq!(document.kind(), DocumentKind::Evidence);
    assert_eq!(document.text(), "会議費 取引先A");
}

#[test]
fn fr_srh_003_document_rejects_empty_and_blank_text() {
    assert_eq!(doc("id-1", ""), Err(ValidationError::EmptyText));
    assert_eq!(doc("id-1", "  \n\t "), Err(ValidationError::EmptyText));
}

#[test]
fn fr_srh_003_document_rejects_oversized_text() {
    let text = "あ".repeat(MAX_DOCUMENT_TEXT_BYTES);
    assert_eq!(
        doc("id-1", &text),
        Err(ValidationError::TextTooLong { max_bytes: MAX_DOCUMENT_TEXT_BYTES })
    );
}

#[test]
fn fr_srh_003_document_rejects_control_characters() {
    assert_eq!(doc("id-1", "会議費\u{0}"), Err(ValidationError::ControlCharacter));
    assert_eq!(doc("id-1", "会議費\u{1b}[31m"), Err(ValidationError::ControlCharacter));
}

#[test]
fn fr_srh_003_document_id_rejects_empty_whitespace_and_control() {
    assert_eq!(DocumentId::new(""), Err(ValidationError::EmptyId));
    assert_eq!(DocumentId::new("  "), Err(ValidationError::EmptyId));
    assert_eq!(DocumentId::new("a b"), Err(ValidationError::InvalidIdCharacter));
    assert_eq!(DocumentId::new("a\nb"), Err(ValidationError::InvalidIdCharacter));
}

#[test]
fn fr_srh_003_document_id_rejects_oversized_id() {
    let id = "a".repeat(129);
    assert_eq!(DocumentId::new(&id), Err(ValidationError::IdTooLong));
}

#[test]
fn fr_srh_004_batch_rejects_duplicate_ids() {
    let documents = vec![doc("id-1", "会議費").expect("正当"), doc("id-1", "旅費").expect("正当")];
    assert_eq!(validate_documents(&documents), Err(ValidationError::DuplicateId));
}

#[test]
fn fr_srh_004_batch_accepts_empty_and_distinct_ids() {
    assert_eq!(validate_documents(&[]), Ok(()));
    let documents = vec![doc("id-1", "会議費").expect("正当"), doc("id-2", "旅費").expect("正当")];
    assert_eq!(validate_documents(&documents), Ok(()));
}

#[test]
fn fr_srh_005_query_accepts_text_and_limit() {
    let query = SearchQuery::new("去年の会議費っぽい領収書".to_owned(), 10).expect("正当");
    assert_eq!(query.limit(), 10);
    assert_eq!(query.text(), "去年の会議費っぽい領収書");
}

#[test]
fn fr_srh_005_query_rejects_empty_blank_and_oversized_text() {
    assert_eq!(SearchQuery::new(String::new(), 10), Err(ValidationError::EmptyText));
    assert_eq!(SearchQuery::new("   ".to_owned(), 10), Err(ValidationError::EmptyText));
    let text = "あ".repeat(MAX_QUERY_TEXT_BYTES);
    assert_eq!(
        SearchQuery::new(text, 10),
        Err(ValidationError::TextTooLong { max_bytes: MAX_QUERY_TEXT_BYTES })
    );
}

#[test]
fn fr_srh_005_query_rejects_zero_and_excessive_limit() {
    assert_eq!(SearchQuery::new("会議費".to_owned(), 0), Err(ValidationError::InvalidLimit));
    assert_eq!(
        SearchQuery::new("会議費".to_owned(), MAX_LIMIT + 1),
        Err(ValidationError::InvalidLimit)
    );
    assert!(SearchQuery::new("会議費".to_owned(), MAX_LIMIT).is_ok());
    assert!(SearchQuery::new("会議費".to_owned(), 1).is_ok());
}

#[test]
fn fr_srh_006_candidate_rejects_non_finite_score() {
    let id = DocumentId::new("id-1").expect("正当");
    assert_eq!(Candidate::new(id.clone(), f32::NAN), Err(ValidationError::NonFiniteScore));
    assert_eq!(Candidate::new(id.clone(), f32::INFINITY), Err(ValidationError::NonFiniteScore));
    assert_eq!(Candidate::new(id, f32::NEG_INFINITY), Err(ValidationError::NonFiniteScore));
}

#[test]
fn fr_srh_006_ranking_is_score_desc_then_id_asc_and_truncates() {
    let candidate = |id: &str, score: f32| {
        Candidate::new(DocumentId::new(id).expect("正当"), score).expect("正当")
    };
    let ranked = rank_candidates(
        vec![
            candidate("id-b", 0.5),
            candidate("id-a", 0.5),
            candidate("id-c", 0.9),
            candidate("id-d", 0.1),
        ],
        3,
    )
    .expect("正当");
    let ids: Vec<&str> = ranked.iter().map(|c| c.id().as_str()).collect();
    assert_eq!(ids, vec!["id-c", "id-a", "id-b"]);
}

#[test]
fn fr_srh_006_ranking_rejects_duplicate_ids_and_invalid_limit() {
    let candidate =
        |score: f32| Candidate::new(DocumentId::new("id-1").expect("正当"), score).expect("正当");
    assert_eq!(
        rank_candidates(vec![candidate(0.5), candidate(0.9)], 10),
        Err(ValidationError::DuplicateId)
    );
    assert_eq!(rank_candidates(vec![candidate(0.5)], 0), Err(ValidationError::InvalidLimit));
    assert_eq!(
        rank_candidates(vec![candidate(0.5)], MAX_LIMIT + 1),
        Err(ValidationError::InvalidLimit)
    );
}

#[test]
fn fr_srh_007_index_status_distinguishes_unavailable() {
    assert!(IndexStatus::Current.is_usable());
    assert!(IndexStatus::Refreshed.is_usable());
    assert!(IndexStatus::Rebuilt.is_usable());
    assert!(!IndexStatus::Unavailable.is_usable());
}

#[test]
fn fr_srh_009_error_messages_do_not_echo_input_text() {
    let secret = "取引先Aの秘密の摘要";
    let error = doc("id-1", &format!("{secret}\u{0}")).expect_err("拒否する");
    assert!(!error.to_string().contains(secret));
}

proptest::proptest! {
    #[test]
    fn fr_srh_006_ranking_never_increases_score(
        scores in proptest::collection::vec(-1000.0_f32..1000.0, 0..50),
    ) {
        let candidates: Vec<Candidate> = scores
            .iter()
            .enumerate()
            .map(|(index, score)| {
                Candidate::new(
                    DocumentId::new(&format!("id-{index}")).expect("正当"),
                    *score,
                )
                .expect("有限")
            })
            .collect();
        let ranked = rank_candidates(candidates, MAX_LIMIT).expect("正当");
        let ordered = ranked.windows(2).all(|pair| {
            pair[0].score().total_cmp(&pair[1].score()) == std::cmp::Ordering::Greater
                || (pair[0].score().total_cmp(&pair[1].score()) == std::cmp::Ordering::Equal
                    && pair[0].id() < pair[1].id())
        });
        proptest::prop_assert!(ordered);
    }

    #[test]
    fn fr_srh_005_query_limit_is_accepted_exactly_in_range(limit in 0_usize..300) {
        let accepted = SearchQuery::new("会議費".to_owned(), limit).is_ok();
        proptest::prop_assert_eq!(accepted, (1..=MAX_LIMIT).contains(&limit));
    }
}
