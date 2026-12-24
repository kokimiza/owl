//! 揮発性の索引（要件定義 8.31.5 の受入基準 1・4・5・9）。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::fs;
use std::path::{Path, PathBuf};

use shittaka::index::{Index, IndexError, sweep_stale};
use shittaka::{DocumentId, DocumentKind, SearchDocument, SearchQuery, ValidationError};

/// テストごとの親ディレクトリ（名前は索引の頭 `shittaka-` と重ならないようにする）。
struct Parent(PathBuf);

impl Parent {
    fn new(name: &str) -> Self {
        let path =
            std::env::temp_dir().join(format!("owl-shittaka-test-{name}-{}", std::process::id()));
        drop(fs::remove_dir_all(&path));
        fs::create_dir_all(&path).expect("parent");
        Self(path)
    }
}

impl Drop for Parent {
    fn drop(&mut self) {
        drop(fs::remove_dir_all(&self.0));
    }
}

fn doc(id: &str, text: &str) -> SearchDocument {
    SearchDocument::new(DocumentId::new(id).expect("id"), DocumentKind::Journal, text.to_owned())
        .expect("document")
}

fn query(text: &str, limit: usize) -> SearchQuery {
    SearchQuery::new(text.to_owned(), limit).expect("query")
}

fn ids(index: &Index, text: &str, limit: usize) -> Vec<String> {
    index
        .search(&query(text, limit))
        .expect("search")
        .iter()
        .map(|c| c.id().as_str().to_owned())
        .collect()
}

fn filled(parent: &Path) -> Index {
    let mut index = Index::create_in(parent).expect("index");
    for (id, text) in [
        ("e-1", "コピー用紙 事務用品 文具店で購入"),
        ("e-2", "電気料金 事務所の電気代"),
        ("e-3", "取引先との打合せの飲食代"),
        ("e-4", "printer paper and toner cartridges"),
    ] {
        index.add(&doc(id, text)).expect("add");
    }
    index
}

/// ディレクトリの下のファイルの中身をすべて読む。
fn all_bytes(dir: &Path) -> Vec<u8> {
    let mut out = Vec::new();
    for entry in fs::read_dir(dir).expect("read dir").flatten() {
        let path = entry.path();
        if path.is_dir() {
            out.extend(all_bytes(&path));
        } else {
            out.extend(fs::read(&path).expect("read file"));
        }
    }
    out
}

fn contains(haystack: &[u8], needle: &[u8]) -> bool {
    haystack
        .windows(needle.len())
        .any(|w| w == needle)
}

#[test]
fn fr_srh_001_japanese_query_finds_the_document_by_a_phrase_in_it() {
    let parent = Parent::new("ja");
    let index = filled(&parent.0);
    assert_eq!(
        ids(&index, "コピー用紙", 10)
            .first()
            .map(String::as_str),
        Some("e-1")
    );
    assert_eq!(
        ids(&index, "電気代", 10)
            .first()
            .map(String::as_str),
        Some("e-2")
    );
}

#[test]
fn fr_srh_001_latin_query_finds_the_document() {
    let parent = Parent::new("en");
    let index = filled(&parent.0);
    assert_eq!(ids(&index, "toner", 10), vec!["e-4".to_owned()]);
}

#[test]
fn fr_srh_001_unrelated_query_returns_no_candidates() {
    let parent = Parent::new("none");
    let index = filled(&parent.0);
    assert_eq!(ids(&index, "zebra", 10), Vec::<String>::new());
}

#[test]
fn fr_srh_001_empty_index_returns_no_candidates() {
    let parent = Parent::new("empty");
    let index = Index::create_in(&parent.0).expect("index");
    assert_eq!(index.len(), 0);
    assert_eq!(ids(&index, "コピー用紙", 10), Vec::<String>::new());
}

#[test]
fn fr_srh_005_limit_caps_the_candidates() {
    let parent = Parent::new("limit");
    let mut index = Index::create_in(&parent.0).expect("index");
    for n in 0..20 {
        index
            .add(&doc(&format!("d-{n:02}"), "消耗品 コピー用紙"))
            .expect("add");
    }
    assert_eq!(index.len(), 20);
    assert_eq!(ids(&index, "コピー用紙", 5).len(), 5);
}

#[test]
fn fr_srh_005_order_is_stable_and_ties_are_broken_by_id() {
    let parent = Parent::new("stable");
    let mut index = Index::create_in(&parent.0).expect("index");
    for id in ["c", "a", "b"] {
        index.add(&doc(id, "同じ摘要")).expect("add");
    }
    let first = ids(&index, "摘要", 10);
    assert_eq!(first, vec!["a", "b", "c"]);
    for _ in 0..5 {
        assert_eq!(ids(&index, "摘要", 10), first);
    }
}

#[test]
fn fr_srh_004_duplicate_id_is_rejected_and_the_first_document_stays() {
    let parent = Parent::new("dup");
    let mut index = Index::create_in(&parent.0).expect("index");
    index.add(&doc("x", "電気料金")).expect("add");
    assert_eq!(
        index.add(&doc("x", "コピー用紙")),
        Err(IndexError::Invalid(ValidationError::DuplicateId))
    );
    assert_eq!(index.len(), 1);
    assert_eq!(ids(&index, "電気料金", 10), vec!["x".to_owned()]);
    assert_eq!(ids(&index, "コピー用紙", 10), Vec::<String>::new());
}

#[test]
fn fr_srh_009_index_files_hold_no_text_and_no_ids() {
    let parent = Parent::new("plain");
    let mut index = Index::create_in(&parent.0).expect("index");
    let secrets = ["株式会社ふくろう商事", "owlsecretvendor", "evidence-0123456789"];
    index
        .add(&doc(secrets[2], &format!("{} {}", secrets[0], secrets[1])))
        .expect("add");
    let _found = index
        .search(&query(secrets[1], 10))
        .expect("search");
    let bytes = all_bytes(index.directory());
    assert!(!bytes.is_empty(), "the shard wrote nothing to inspect");
    for secret in secrets {
        assert!(!contains(&bytes, secret.as_bytes()), "plaintext on disk");
    }
}

#[test]
fn fr_srh_009_token_numbers_differ_between_sessions() {
    // 同じ文書でも、起動ごとの鍵が違うのでディスクの中身が一致しない（辞書で逆算できない）。
    let parent = Parent::new("keyed");
    let shard = |index: &mut Index| {
        index
            .add(&doc("a", "コピー用紙 電気料金"))
            .expect("add");
        all_bytes(index.directory())
    };
    let mut first = Index::create_in(&parent.0).expect("index");
    let mut second = Index::create_in(&parent.0).expect("index");
    assert_ne!(shard(&mut first), shard(&mut second));
}

#[test]
fn fr_srh_009_dropping_the_index_removes_its_directory() {
    let parent = Parent::new("drop");
    let index = filled(&parent.0);
    let dir = index.directory().to_path_buf();
    assert!(dir.is_dir());
    drop(index);
    assert!(!dir.exists());
    assert_eq!(fs::read_dir(&parent.0).expect("read").count(), 0, "lock file left behind");
}

#[test]
fn fr_srh_009_sweep_removes_stale_indexes_but_not_live_ones() {
    let parent = Parent::new("sweep");
    // 電源断で残った索引：ロックファイルはあるが誰もロックしていない
    let stale = parent.0.join("shittaka-00000000000000aa");
    fs::create_dir(&stale).expect("stale dir");
    fs::write(stale.join("segment"), b"x").expect("stale file");
    fs::write(parent.0.join("shittaka-00000000000000aa.lock"), b"").expect("stale lock");
    // ロックファイルのない索引
    let orphan = parent.0.join("shittaka-00000000000000bb");
    fs::create_dir(&orphan).expect("orphan dir");
    // 関係のないもの
    let other = parent.0.join("unrelated");
    fs::create_dir(&other).expect("other dir");

    let live = filled(&parent.0);
    sweep_stale(&parent.0);

    assert!(!stale.exists());
    assert!(
        !parent
            .0
            .join("shittaka-00000000000000aa.lock")
            .exists()
    );
    assert!(!orphan.exists());
    assert!(other.exists());
    assert!(live.directory().is_dir(), "a live index was removed");
    assert_eq!(ids(&live, "toner", 10), vec!["e-4".to_owned()]);
}

#[test]
fn fr_srh_009_sweep_leaves_a_lock_file_that_is_not_yet_locked() {
    let parent = Parent::new("pending");
    // 作っている途中の索引：ロックファイルはまだ掃除の見ない名前で、ロックもされていない
    let pending = parent.0.join("shittaka-00000000000000dd.pending");
    fs::write(&pending, b"").expect("pending lock");
    sweep_stale(&parent.0);
    assert!(pending.exists(), "a lock file being created was removed");
    let index = filled(&parent.0);
    let names: Vec<String> = fs::read_dir(&parent.0)
        .expect("read")
        .filter_map(|e| e.ok()?.file_name().into_string().ok())
        .filter(|n| n.ends_with(".pending") && *n != "shittaka-00000000000000dd.pending")
        .collect();
    assert!(
        names.is_empty(),
        "the new index kept its lock file under the pending name: {names:?}"
    );
    assert!(index.directory().is_dir());
}

#[test]
fn fr_srh_009_creating_an_index_sweeps_stale_ones() {
    let parent = Parent::new("create-sweeps");
    let stale = parent.0.join("shittaka-00000000000000cc");
    fs::create_dir(&stale).expect("stale dir");
    let _index = Index::create_in(&parent.0).expect("index");
    assert!(!stale.exists());
}
