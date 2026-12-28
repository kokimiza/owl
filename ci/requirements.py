"""第 15 章の対応表にある P0 の要件のうち、どのテストの説明文にも現れないものを列挙する（設計書 13.9）。

使い方：python ci/requirements.py          ci/uncovered.txt と違えば失敗する
        python ci/requirements.py --save   ci/uncovered.txt を今の結果に書き換える

一覧は「まだテスト名に現れない要件」の記録で、空にするのが目標。新しく増えれば、テストの説明文から
要件 ID が落ちたか、要件だけを足したことになる。優先度は要件定義書の節の前文と見出しから読む。
"""

import re
import sys
from pathlib import Path

ROOT = Path(__file__).parent.parent
SAVED = ROOT / "ci" / "uncovered.txt"
# 「FR-EVD-001〜002」「FR-MGT-007・009」のような省略も読む
MENTION = re.compile(r"((?:FR|NFR)-[A-Z]+-)(\d{3})((?:\s*[〜・/]\s*\d{3}(?!\d))*)")


def read(path):
    return path.read_text(encoding="utf-8")


def mentioned(text):
    ids = set()
    for prefix, first, rest in MENTION.findall(text):
        last = int(first)
        ids.add(prefix + first)
        for sep, number in re.findall(r"([〜・/])\s*(\d{3})", rest):
            start = last + 1 if sep == "〜" else int(number)
            last = int(number)
            ids.update(f"{prefix}{n:03}" for n in range(start, last + 1))
    return ids


def descriptions(path):
    """テストの説明文：Haskell は文字列リテラル、Rust は関数名（nfr_sec_015_… を NFR-SEC-015 と読む）。"""
    text = read(path)
    if path.suffix == ".rs":
        return "\n".join("-".join(i).upper() for i in re.findall(r"\bfn (?:\w*_)??(n?fr)_([a-z]+)_(\d{3})", text))
    return "\n".join(re.findall(r'"(?:[^"\\\n]|\\.)*"', text))


def later():
    """P0 でない要件：見出しに P1〜P3 とあるもの、前文が P0 に触れず P1〜P3 とする節のもの（見出しに P0 とあるものを除く）、前文が除くもの。"""
    ids = set()
    for path in (ROOT / "docs" / "requirements").rglob("*.md"):
        text = read(path)
        headings = re.findall(r"^##+ FR-.*$", text, re.M)
        # 節ごとに優先度を前文で述べるのは、機能要件（08-functional）だけ
        preface = text.split(headings[0], 1)[0] if headings and path.parent.name == "08-functional" else ""
        whole = "P0" not in preface and re.search(r"P[1-3]", preface)
        ids |= mentioned("\n".join(h for h in headings if (whole and "P0" not in h) or re.search(r"P[1-3]", h)))
        ids |= mentioned("\n".join(re.findall(r"(FR-[A-Z]+-\d{3})を除き", preface)))
    return ids


def main():
    table = re.findall(r"^\| ([^|]+)\|", read(ROOT / "docs" / "design" / "15-traceability.md"), re.M)
    required = mentioned("\n".join(table)) - later()
    tests = [*(ROOT / "test").rglob("*.hs"), *(ROOT / "crates").glob("*/tests/**/*.rs"), *(ROOT / "crates").glob("*/src/**/*.rs")]
    covered = set().union(*(mentioned(descriptions(path)) for path in tests))
    if not required or not covered:
        sys.exit("要件またはテストの要件 ID を一つも読めない")
    missing = sorted(required - covered)
    print(f"P0 の要件 {len(required)} 件のうち {len(missing)} 件がテストの説明文に現れない")
    if "--save" in sys.argv:
        SAVED.write_text("".join(f"{i}\n" for i in missing), encoding="utf-8", newline="\n")
        return
    saved = read(SAVED).split()
    for i in sorted(set(missing) - set(saved)):
        print(f"  新しく現れなくなった：{i}")
    for i in sorted(set(saved) - set(missing)):
        print(f"  現れるようになった（--save で一覧を更新する）：{i}")
    if missing != saved:
        sys.exit(1)


main()
