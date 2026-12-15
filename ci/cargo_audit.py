"""Rust の依存（crates/Cargo.lock）を cargo audit で確かめ、脆弱性と警告（unsound・unmaintained・yanked）を
すべて説明できる状態に保つ。

使い方：python ci/cargo_audit.py
cargo audit は警告だけなら成功で終わるので、そのままでは unsound の勧告が黙って通る。ここでは警告も含めて、
EXCEPTIONS に責任者・期限・理由と代替策を書いたものだけを通す（CLAUDE.md 2）。期限を過ぎた例外は例外として扱わない。
"""

import json
import subprocess
import sys
from datetime import date
from pathlib import Path

LOCK = Path(__file__).parent.parent / "crates" / "Cargo.lock"

QDRANT = (
    "qdrant-edge 0.9.0（shittaka、P1 の探索検索）の推移的依存で、単独では上げられない。"
    "利用者がリスクを受容した（要件定義 8.31.7）。shittaka は owl の子プロセスとして、"
    "最小限の射影だけを受け取る（鍵・正本を持たない）。止めても記帳と法定検索は変わらない（FR-SRH-007）。"
)
HEAPLESS = (
    QDRANT + "heapless 0.8.0 は geo → rstar 経由で、地理情報の payload 索引に使われる。"
    "shittaka は payload も geo 索引も作らない。修正版の 0.9.4 に上がるか、qdrant-edge が依存を外したら例外を消す"
)
UNMAINTAINED = QDRANT + "保守終了の告知であり既知の脆弱性ではない。qdrant-edge の更新で置き換わるのを待つ"

# 勧告の ID：（責任者、期限、理由と代替策）
EXCEPTIONS = {
    **{
        f"RUSTSEC-2026-{n:04}": ("ukihot", date(2027, 6, 30), HEAPLESS)
        for n in range(574, 583)
    },
    "RUSTSEC-2025-0141": ("ukihot", date(2027, 6, 30), "bincode。" + UNMAINTAINED),
    "RUSTSEC-2026-0543": ("ukihot", date(2027, 6, 30), "chrono。" + UNMAINTAINED),
    "RUSTSEC-2026-0542": ("ukihot", date(2027, 6, 30), "humantime。" + UNMAINTAINED),
    "RUSTSEC-2021-0127": ("ukihot", date(2027, 6, 30), "serde_cbor。" + UNMAINTAINED),
}


def main():
    run = subprocess.run(
        ["cargo", "audit", "--json", "--file", str(LOCK)],
        check=False, capture_output=True,
        text=True,
        encoding="utf-8",
    )
    try:
        report = json.loads(run.stdout)
    except json.JSONDecodeError:
        sys.exit(f"cargo audit の結果を読めない：{run.stderr.strip()}")
    findings = [("vulnerability", f) for f in report["vulnerabilities"]["list"]] + [
        (kind, f) for kind, found in report.get("warnings", {}).items() for f in found
    ]
    excepted = {i for i, (_, until, _) in EXCEPTIONS.items() if date.today() <= until}
    open_ = [
        (kind, f)
        for kind, f in findings
        if (f.get("advisory") or {}).get("id") not in excepted
    ]
    print(f"Rust の依存：勧告 {len(findings)} 件（例外 {len(findings) - len(open_)} 件）")
    for kind, f in open_:
        advisory = (f.get("advisory") or {}).get("id", "-")
        print(f"  {kind} {f['package']['name']} {f['package']['version']}：{advisory}")
    if open_:
        sys.exit(1)


main()
