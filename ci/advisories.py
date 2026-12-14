"""固定した Haskell の依存（cabal.project.freeze）に、公開された脆弱性がないかを OSV で確かめる。

使い方：python ci/advisories.py
Haskell の勧告（HSEC）は https://osv.dev が配る。Rust の依存は cargo audit が受け持つ。
GHC に付属して固定していないもの（unix など）は見ない。例外にするなら EXCEPTIONS に責任者・理由・期限・
代替策を書く（CLAUDE.md 2）。期限を過ぎた例外は例外として扱わない。
"""

import json
import re
import sys
import urllib.request
from datetime import date
from pathlib import Path

FREEZE = Path(__file__).parent.parent / "cabal.project.freeze"

# 勧告の ID：（責任者、期限、理由と代替策）
EXCEPTIONS = {
    "HSEC-2026-0006": (
        "ukihot",
        date(2027, 6, 30),
        "GHC 9.14.1 に付属する Cabal で、単独では上げられない。使うのは hasskey の Setup.hs（ビルド時だけ）で、"
        "owl には含まれない。ビルド先とソースに同じ名前のヘッダーを置かないことで避ける。GHC を上げるときに外す",
    ),
    "HSEC-2023-0007": (
        "ukihot",
        date(2027, 6, 30),
        "修正版のない base の Numeric.readFloat の問題。owl は readFloat を使わず、金額と率は整数と十進の"
        "文字列から正確に読む。外からの入力を readFloat で読まないことで避ける",
    ),
}


def main():
    pins = re.findall(r"any\.(\S+) ==([\d.]+)", FREEZE.read_text(encoding="utf-8"))
    if not pins:
        sys.exit("固定した依存を一つも読めない")
    queries = [{"package": {"name": n, "ecosystem": "Hackage"}, "version": v} for n, v in pins]
    request = urllib.request.Request(
        "https://api.osv.dev/v1/querybatch",
        json.dumps({"queries": queries}).encode(),
        {"Content-Type": "application/json"},
    )
    with urllib.request.urlopen(request, timeout=60) as response:
        results = json.load(response)["results"]
    if len(results) != len(pins):
        sys.exit("OSV の応答の件数が合わない")
    found = [(n, v, hit["id"]) for (n, v), r in zip(pins, results) for hit in r.get("vulns", [])]
    excepted = {i for i, (_, until, _) in EXCEPTIONS.items() if date.today() <= until}
    open_ = [f for f in found if f[2] not in excepted]
    print(f"Haskell の依存 {len(pins)} 件：既知の脆弱性 {len(found)} 件（例外 {len(found) - len(open_)} 件）")
    for name, version, advisory in open_:
        print(f"  {name} {version}：https://osv.dev/vulnerability/{advisory}")
    if open_:
        sys.exit(1)


main()
