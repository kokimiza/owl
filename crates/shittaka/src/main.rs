//! shittaka：owl の子プロセスとして動く探索・類似検索（要件定義 8.31、DEC-041）。
//!
//! 起動のしかた：`shittaka --pipe <名前>`。標準入力の 1 行目でセッショントークン（16 進 64 文字）を受け取る
//! （コマンドライン引数・環境変数には置かない）。owl が作った IPC の口に接続し、owl が閉じたら終わる。
//! Windows では `<名前>-up`（shittaka → owl）と `<名前>-down`（owl → shittaka）の 2 本の Named Pipe、
//! Unix では `<名前>` の Unix Domain Socket を使う。索引は揮発性で、終わるときに消す。
//! ログは出さない。平文の摘要・取引先・クエリを表示しない。

// 画面を持たない owl から起動されたとき、Windows が空のコンソールの窓を開かないようにする。
#![cfg_attr(windows, windows_subsystem = "windows")]

use std::io::BufRead;
use std::process::ExitCode;

use shittaka::index::Index;
use shittaka::ipc::{self, IpcError, SessionToken};

/// 起動の引数・トークンが読めない。
const USAGE: u8 = 2;
/// IPC の失敗・拒否。
const FAILED: u8 = 1;

fn main() -> ExitCode {
    let mut args = std::env::args().skip(1);
    let (Some("--pipe"), Some(pipe), None) = (args.next().as_deref(), args.next(), args.next())
    else {
        return ExitCode::from(USAGE);
    };
    let mut line = String::new();
    if std::io::stdin()
        .lock()
        .read_line(&mut line)
        .is_err()
    {
        return ExitCode::from(USAGE);
    }
    let token = SessionToken::from_hex(line.trim_end());
    zeroize::Zeroize::zeroize(&mut line);
    let Some(token) = token else {
        return ExitCode::from(USAGE);
    };
    match run(&pipe, &token) {
        Ok(()) => ExitCode::SUCCESS,
        Err(_) => ExitCode::from(FAILED),
    }
}

#[cfg(windows)]
fn run(pipe: &str, token: &SessionToken) -> Result<(), IpcError> {
    use std::fs::OpenOptions;
    let up = OpenOptions::new()
        .write(true)
        .open(format!("{pipe}-up"))?;
    let down = OpenOptions::new()
        .read(true)
        .open(format!("{pipe}-down"))?;
    ipc::serve(down, up, token, Index::create)
}

#[cfg(unix)]
fn run(pipe: &str, token: &SessionToken) -> Result<(), IpcError> {
    let stream = std::os::unix::net::UnixStream::connect(pipe)?;
    let reader = stream.try_clone()?;
    ipc::serve(reader, stream, token, Index::create)
}
