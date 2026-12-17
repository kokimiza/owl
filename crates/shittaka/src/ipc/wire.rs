//! `proto/owl/search/v1/search.proto` を写した型（prost の derive で符号化する）。
//!
//! 欄の番号と型は定義と一致させる。一致は `proto/owl/search/v1/vectors.txt` の符号化の例で確かめる。
//! ここの値は検証前の外部入力で、[`super`] の型付きの値に変換するときに確かめる。

#![allow(missing_docs, reason = "search.proto の各欄の説明を参照する")]

/// owl → shittaka。
#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct ToSearch {
    #[prost(oneof = "to_search::Body", tags = "1, 2, 3")]
    pub body: Option<to_search::Body>,
}

/// [`ToSearch`] の中身。
pub mod to_search {
    #![allow(missing_docs, reason = "search.proto の各欄の説明を参照する")]

    /// 中身の種類。
    #[derive(Clone, PartialEq, Eq, prost::Oneof)]
    pub enum Body {
        #[prost(message, tag = "1")]
        Document(super::Document),
        #[prost(message, tag = "2")]
        Query(super::Query),
        #[prost(message, tag = "3")]
        Seal(super::Seal),
    }
}

/// 文書の種別。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum Kind {
    Unspecified = 0,
    Evidence = 1,
    Journal = 2,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Document {
    #[prost(string, tag = "1")]
    pub id: String,
    #[prost(enumeration = "Kind", tag = "2")]
    pub kind: i32,
    #[prost(string, tag = "3")]
    pub text: String,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Query {
    #[prost(string, tag = "1")]
    pub text: String,
    #[prost(uint32, tag = "2")]
    pub limit: u32,
}

#[derive(Clone, Copy, PartialEq, Eq, prost::Message)]
pub struct Seal {}

/// shittaka → owl。
#[derive(Clone, PartialEq, prost::Message)]
pub struct FromSearch {
    #[prost(oneof = "from_search::Body", tags = "1, 2, 3, 4, 5")]
    pub body: Option<from_search::Body>,
}

/// [`FromSearch`] の中身。
pub mod from_search {
    #![allow(missing_docs, reason = "search.proto の各欄の説明を参照する")]

    /// 中身の種類。
    #[derive(Clone, PartialEq, prost::Oneof)]
    pub enum Body {
        #[prost(message, tag = "1")]
        Hello(super::Hello),
        #[prost(message, tag = "2")]
        Results(super::Results),
        #[prost(message, tag = "3")]
        Rejected(super::Rejected),
        #[prost(message, tag = "4")]
        Progress(super::Progress),
        #[prost(message, tag = "5")]
        Ready(super::Ready),
    }
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Hello {
    #[prost(uint32, tag = "1")]
    pub version: u32,
    #[prost(bytes = "vec", tag = "2")]
    pub token: Vec<u8>,
}

#[derive(Clone, PartialEq, prost::Message)]
pub struct Results {
    #[prost(message, repeated, tag = "1")]
    pub candidates: Vec<Candidate>,
}

#[derive(Clone, PartialEq, prost::Message)]
pub struct Candidate {
    #[prost(string, tag = "1")]
    pub id: String,
    #[prost(float, tag = "2")]
    pub score: f32,
}

#[derive(Clone, PartialEq, Eq, prost::Message)]
pub struct Rejected {
    #[prost(enumeration = "Reason", tag = "1")]
    pub reason: i32,
}

#[derive(Clone, Copy, PartialEq, Eq, prost::Message)]
pub struct Progress {
    #[prost(uint32, tag = "1")]
    pub indexed: u32,
}

#[derive(Clone, Copy, PartialEq, Eq, prost::Message)]
pub struct Ready {
    #[prost(uint32, tag = "1")]
    pub count: u32,
}

/// 拒否の理由。
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, prost::Enumeration)]
#[repr(i32)]
pub enum Reason {
    Unspecified = 0,
    InvalidId = 1,
    InvalidText = 2,
    InvalidLimit = 3,
    DuplicateId = 4,
    Malformed = 5,
    IndexFailed = 6,
}
