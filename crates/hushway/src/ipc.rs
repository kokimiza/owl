//! owl との IPC（設計書 9.9.3・9.9.4、`proto/owl/ipc/v1/ipc.proto`）。
//!
//! 4 バイト（ビッグエンディアン）の長さを前置した Protocol Buffers のメッセージを交わす。
//! hushway は接続するとまず [`Hello`](wire::Hello)（版とセッショントークン）を送り、owl の
//! `Start` を受けてから待ち受けを始める。owl からの値はすべて信頼できない入力として、長さ・型・
//! 識別子を確かめてから使う（NFR-SEC-014）。秘密の値を含む符号化の領域は、送った後に消す。

mod event;
mod framing;
mod request;
mod token;
pub mod wire;

use std::fmt;
use std::io;

use tokio::io::{AsyncRead, AsyncWrite};
use tokio::sync::mpsc;

use crate::node::{self, Command, Event, Node, NodeError};

pub use event::{encode_event, encode_hello, encode_scan_results, encode_start_failed};
pub use framing::{read_frame, write_frame};
pub use request::{NodeCommand, Request, decode_request};
pub use token::SessionToken;

/// プロトコルの版。
pub const VERSION: u32 = 1;
/// メッセージの最大長（バイト）。
pub const MAX_MESSAGE: usize = 16 * 1024 * 1024;
/// セッショントークンの長さ（バイト）。
pub const TOKEN_LEN: usize = 32;

/// IPC の失敗。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IpcError {
    /// 読み書きに失敗した
    Io(io::ErrorKind),
    /// 最大長を超えるメッセージ
    TooLarge,
    /// 符号化・長さ・識別子・値が定義に合わない
    Malformed,
    /// 順序に合わないメッセージ（`Start` の前の指示、2 度目の `Start`）
    OutOfOrder,
    /// 待ち受けを始められなかった
    StartFailed(wire::Failure),
}

impl fmt::Display for IpcError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(kind) => write!(f, "ipc i/o: {kind}"),
            Self::TooLarge => f.write_str("ipc message too large"),
            Self::Malformed => f.write_str("malformed ipc message"),
            Self::OutOfOrder => f.write_str("ipc message out of order"),
            Self::StartFailed(failure) => write!(f, "could not start: {failure:?}"),
        }
    }
}

impl std::error::Error for IpcError {}

impl From<io::Error> for IpcError {
    fn from(e: io::Error) -> Self {
        Self::Io(e.kind())
    }
}

/// owl と駆動部をつなぐ。owl が閉じたら `Ok` で終わる。
///
/// # Errors
///
/// IPC の失敗、順序や値が定義に合わないメッセージ、待ち受けを始められないとき。
pub async fn serve<R, W>(mut reader: R, mut writer: W, token: SessionToken) -> Result<(), IpcError>
where
    R: AsyncRead + Unpin + Send + 'static,
    W: AsyncWrite + Unpin,
{
    write_frame(&mut writer, encode_hello(&token)).await?;
    drop(token);
    let Some(first) = read_frame(&mut reader).await? else {
        return Ok(());
    };
    let Request::Start { peer, listen, discovery } = decode_request(&first)? else {
        return Err(IpcError::OutOfOrder);
    };
    let node = match node::start_with_discovery(peer, listen, discovery).await {
        Ok(node) => node,
        Err(e) => {
            let failure = start_failure(&e);
            write_frame(&mut writer, encode_start_failed(failure)).await?;
            return Err(IpcError::StartFailed(failure));
        },
    };
    relay(reader, writer, node).await
}

/// owl の指示を駆動部へ、駆動部の知らせを owl へ渡し続ける。owl が閉じたら `Ok` で終わる。
///
/// # Errors
///
/// IPC の失敗、順序や値が定義に合わないメッセージ。
pub async fn relay<R, W>(reader: R, writer: W, node: Node) -> Result<(), IpcError>
where
    R: AsyncRead + Unpin + Send + 'static,
    W: AsyncWrite + Unpin,
{
    // 読み込みは取り消せないので別のタスクで行い、確かめた指示だけを受け取る
    let (requests, inbox) = mpsc::channel(CHANNEL);
    drop(tokio::spawn(read_requests(reader, requests)));
    let (scans, scan_results) = mpsc::channel::<Vec<u8>>(CHANNEL);
    // 二つの向きは互いを待たせない。駆動部は知らせを渡し終えるまで指示を読まないので、指示を渡すのを
    // 待つ間に知らせを読まなければ、両方の列が満ちたときに永久に止まる
    tokio::select! {
        ended = forward_requests(inbox, node.commands, scans) => ended,
        ended = forward_events(writer, node.events, scan_results) => ended,
    }
}

/// 確かめた指示を駆動部に渡し、走査を始める。
async fn forward_requests(
    mut inbox: mpsc::Receiver<Result<Request, IpcError>>,
    commands: mpsc::Sender<Command>,
    scans: mpsc::Sender<Vec<u8>>,
) -> Result<(), IpcError> {
    while let Some(request) = inbox.recv().await {
        match request? {
            Request::Command(command) => {
                if commands.send(command.into()).await.is_err() {
                    return Ok(());
                }
            },
            Request::Scan { request, root, limits, mode } => {
                // 走査は同期・QUIC の駆動を止めないよう別のスレッドで行う。
                let scans = scans.clone();
                drop(tokio::task::spawn_blocking(move || {
                    let result = crate::discovery::scan(&root, limits, mode);
                    for message in encode_scan_results(request, &result) {
                        if scans.blocking_send(message).is_err() {
                            return;
                        }
                    }
                }));
            },
            Request::Start { .. } => return Err(IpcError::OutOfOrder),
        }
    }
    Ok(())
}

/// 駆動部の知らせと走査の結果を owl に書く。
async fn forward_events<W: AsyncWrite + Unpin>(
    mut writer: W,
    mut events: mpsc::Receiver<Event>,
    mut scan_results: mpsc::Receiver<Vec<u8>>,
) -> Result<(), IpcError> {
    loop {
        let message = tokio::select! {
            message = scan_results.recv() => message,
            event = events.recv() => event.as_ref().map(encode_event),
        };
        match message {
            Some(message) => write_frame(&mut writer, message).await?,
            None => return Ok(()),
        }
    }
}

/// owl からの指示の待ち行列の長さ。
const CHANNEL: usize = 64;

/// owl からの指示を読み続ける。閉じたら終わり、読めない・順序の合わない指示なら失敗を渡して終わる。
async fn read_requests<R: AsyncRead + Unpin>(
    mut reader: R,
    requests: mpsc::Sender<Result<Request, IpcError>>,
) {
    loop {
        let request = match read_frame(&mut reader).await {
            Ok(Some(bytes)) => match decode_request(&bytes) {
                Ok(Request::Start { .. }) => Err(IpcError::OutOfOrder),
                Ok(request) => Ok(request),
                Err(e) => Err(e),
            },
            Ok(None) => return,
            Err(e) => Err(e),
        };
        let failed = request.is_err();
        if requests.send(request).await.is_err() || failed {
            return;
        }
    }
}

fn start_failure(e: &NodeError) -> wire::Failure {
    match e {
        NodeError::Io(e) => match e.kind() {
            io::ErrorKind::AddrInUse => wire::Failure::AddressInUse,
            io::ErrorKind::AddrNotAvailable => wire::Failure::AddressNotAvailable,
            io::ErrorKind::PermissionDenied => wire::Failure::PermissionDenied,
            _ => wire::Failure::Other,
        },
        NodeError::Tls(_) => wire::Failure::Tls,
    }
}
