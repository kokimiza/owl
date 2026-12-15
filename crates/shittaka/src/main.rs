//! shittaka：owl の子プロセスとして動く探索・類似検索（要件定義 8.31、DEC-041）。
//!
//! 現時点では雛形であり、IPC はまだ実装していない。引数なし、または
//! `--version` で版と役割を表示して終わる。それ以外の引数は拒否する。
//! 将来は hushway と同じく、owl が作った IPC の口に接続し、最小限の
//! 検索用射影だけを受け取り、候補の識別子・スコア・索引の鮮度だけを返す。
//! ログは出さない。平文の摘要・取引先・クエリを表示しない。

use std::io::Write;
use std::process::ExitCode;

/// 起動の引数が読めない。
const USAGE: u8 = 2;
/// 出力に失敗した。
const FAILED: u8 = 1;

fn main() -> ExitCode {
    let mut args = std::env::args().skip(1);
    if let (None | Some("--version"), None) = (args.next().as_deref(), args.next()) {
        let line = format!(
            "shittaka {}（OWL の探索・類似検索。IPC は未実装）\n",
            env!("CARGO_PKG_VERSION")
        );
        match std::io::stdout()
            .lock()
            .write_all(line.as_bytes())
        {
            Ok(()) => ExitCode::SUCCESS,
            Err(_) => ExitCode::from(FAILED),
        }
    } else {
        if std::io::stderr()
            .lock()
            .write_all("使い方: shittaka [--version]\n".as_bytes())
            .is_err()
        {
            // 使い方も出せない場合は、終了コードだけで知らせる。
        }
        ExitCode::from(USAGE)
    }
}
