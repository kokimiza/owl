"""文書の「索引」が、探索検索（shittaka）のものか、理由を挙げた別の意味のものに限られることを確かめる。

法定検索は索引を持たず、開いた帳簿の状態を全件調べる（設計書 9.13.2）。以前あった SQLite の索引を前提にした文が
残ると、実装と判定がそれに合わせて作られてしまう。行かそれを含む見出しが探索検索に触れていれば通す。
ほかの意味の索引は OTHER に、ファイルと文の形と理由を挙げる。
"""

import re
import sys
from pathlib import Path

ROOT = Path(__file__).parent.parent
INDEX = re.compile(r"索引|SQLite|検索用 ?Index|SearchIndex")
EXPLORATORY = re.compile(r"shittaka|探索|類似")
OTHER = {
    "CLAUDE.md": [(r"法定検索は索引を持たず", "索引を持たないと述べる")],
    "docs/requirements/20-non-functional.md": [(r"検索のために索引を持つ場合は", "持つ場合の条件")],
    "docs/requirements/29-decisions.md": [(r"法定検索は索引を持たず", "索引を持たないと述べる")],
    "docs/design/02-decisions.md": [(r"再構築可能なキャッシュ・索引を正本としない", "派生データ一般の原則")],
    "docs/design/03-architecture.md": [(r"Storage Provider・IPC・索引|スコア・索引の鮮度", "探索検索の索引を示す構成図")],
    "docs/design/06-domain/03-evidence.md": [(r"読み取り側の索引、9\.13", "OCR などの派生データの置き場")],
    "docs/design/06-domain/13-traceability.md": [(r"索引", "採らなかった案の説明（メモリの中の対応表）")],
    "docs/design/06-domain/14-history.md": [(r"名称の索引を更新|短縮 ID の索引", "メモリの中の対応表")],
    "docs/design/06-domain/19-legal-rule.md": [(r"規則を引く索引", "メモリの中の対応表")],
    "docs/design/06-domain/20-preservation.md": [(r"索引を持たず", "索引を持たないと述べる")],
    "docs/design/06-domain/21-storage.md": [(r"索引", "保存先のファイル探索の結果")],
    "docs/design/09-persistence/05-write.md": [(r"索引", "Pack の先頭の目次")],
    "docs/design/09-persistence/08-crypto.md": [(r"SQLite .*依存していない", "依存していないと述べる")],
    "docs/design/09-persistence/13-derived.md": [(r"索引を持たない|古い索引による漏れがない|以前は SQLite", "やめた経緯")],
    "docs/design/12-non-functional.md": [
        (r"派生データ（キャッシュ・索引）", "暗号化して保存する派生データの一般則"),
        (r"SQLite", "やめる前の測定の記録"),
        (r"短縮 ID|全件の索引|状態の索引の鍵", "メモリの中の対応表"),
    ],
    "docs/design/16-visual.md": [(r"索引付きの保存場所", "ブラウザの IndexedDB")],
    "docs/data-format.md": [(r"索引", "Pack の先頭の目次")],
    "docs/tracker/README.md": [(r"以前の暗号化した SQLite の索引", "やめた経緯"), (r"索引", "作業の記録")],
}


def unexplained(path):
    name = path.relative_to(ROOT).as_posix()
    headings = {}
    for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if heading := re.match(r"(#+) ", line):
            level = len(heading[1])
            headings = {k: v for k, v in headings.items() if k < level} | {level: line}
        if not INDEX.search(line) or any(map(EXPLORATORY.search, [line, *headings.values()])):
            continue
        if not any(re.search(pattern, line) for pattern, _ in OTHER.get(name, [])):
            yield f"{name}:{number}: 探索検索のものか分からない索引の記述：{line.strip()[:100]}"


def main() -> int:
    files = [ROOT / "CLAUDE.md", ROOT / "README.md", *sorted((ROOT / "docs").rglob("*.md"))]
    problems = [p for f in files for p in unexplained(f)]
    print("\n".join(problems) or f"索引の記述は、探索検索のものか理由を挙げたものだけ（{len(files)} 件の文書）")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
