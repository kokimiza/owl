"""受入条件（要件定義書 25 章の AC-001〜）とテストの対応表 test/Acceptance/Coverage.md を、テストの説明文から作る（設計書 13.7）。

使い方：python ci/acceptance.py          表が今のテストと違うか、完了した Phase の受入条件がテストに現れなければ失敗する
        python ci/acceptance.py --save   表を今のテストから書き直す（受入条件の欠落は --save でも失敗する）

「一部」は ID を説明文に含むテストの中に、まだ満たさないので保留にしたもの（xit と同じ行に ID を書いたもの）があることを示す。
「あり」は ID を説明文に含むテストがあることだけを示し、受入条件をすべて満たしたことは示さない。
受入条件の Phase は基本設計書 14 章の表の行（その行に現れる AC の ID）から、Phase の状態は課題管理表の「全体の状況」から読む。
テストに現れなくてよいのは、受け持つ Phase がどれも「完了」でない受入条件だけである（どの Phase にも属さない受入条件は欠落として扱う）。
説明文の読み方は ci/requirements.py と同じ（Haskell は文字列リテラル、Rust はテスト関数名）。結合テストの Python は先頭の説明文を読む。
"""

import re
import sys
from pathlib import Path

ROOT = Path(__file__).parent.parent
TABLE = ROOT / "test" / "Acceptance" / "Coverage.md"
# 「AC-008〜AC-010」「AC-008〜010」のような範囲も読む
MENTION = re.compile(r"AC-(\d{3})(?:\s*〜\s*(?:AC-)?(\d{3}))?")
RUST = re.compile(r"\bfn (?:\w*_)??ac_(\d{3})")


def read(path):
    return path.read_text(encoding="utf-8")


def mentioned(text):
    ids = set()
    for first, last in MENTION.findall(text):
        ids.update(range(int(first), int(last or first) + 1))
    return ids


def descriptions(path):
    text = read(path)
    if path.suffix == ".rs":
        return " ".join(f"AC-{n}" for n in RUST.findall(text))
    if path.suffix == ".py":
        # 結合テスト（test/e2e）は、筋書きを書いたモジュールの説明文を読む
        return text.split('"""', 2)[1] if text.startswith('"""') else ""
    return "\n".join(re.findall(r'"(?:[^"\\\n]|\\.)*"', text))


def phases_of_criteria():
    """受入条件の ID → それを受け持つ Phase の番号の集合（基本設計書 14 章の表）。"""
    phases = {}
    for line in read(ROOT / "docs" / "design" / "14-implementation-order.md").splitlines():
        row = re.match(r"^\| (\d+) \|", line)
        if row:
            for n in mentioned(line):
                phases.setdefault(n, set()).add(int(row.group(1)))
    return phases


def completed_phases():
    """課題管理表の「全体の状況」で「完了」の Phase の番号。"""
    status = re.compile(r"^\| (\d+) \| [^|]* \| [^|]* \| ([^|]+) \|")
    return {int(m.group(1)) for line in read(ROOT / "docs" / "tracker" / "README.md").splitlines() if (m := status.match(line)) and m.group(2).strip() == "完了"}


def main():
    defined = sorted(mentioned("\n".join(re.findall(r"^\| (AC-\d{3}) \|", read(ROOT / "docs" / "requirements" / "25-acceptance.md"), re.M))))
    # パスの文字列で並べる（Path の比較は Windows で大文字小文字を区別せず、OS で順序が変わる）
    tests = sorted(
        [*(ROOT / "test").rglob("*.hs"), *(ROOT / "test").rglob("*.py"), *(ROOT / "crates").glob("*/tests/**/*.rs"), *(ROOT / "crates").glob("*/src/**/*.rs")],
        key=lambda path: path.relative_to(ROOT).as_posix(),
    )
    files = {}
    held = set()
    for path in tests:
        for n in mentioned(descriptions(path)):
            files.setdefault(n, []).append(path.relative_to(ROOT).as_posix())
        if path.suffix == ".hs":
            held |= mentioned("\n".join(line for line in read(path).splitlines() if re.search(r"\bxit\b", line)))
    if not defined:
        sys.exit("受入条件を一つも読めない")
    rows = [
        f"| AC-{n:03} | {'<br>'.join(f'`{f}`' for f in files[n]) if n in files else '—'} | {'一部' if n in held else 'あり' if n in files else 'なし'} |"
        for n in defined
    ]
    header = read(TABLE).split("| 受入条件 |", 1)[0]
    table = header + "| 受入条件 | テスト | 状態 |\n| --- | --- | --- |\n" + "\n".join(rows) + "\n"
    missing = [n for n in defined if n not in files]
    phases = phases_of_criteria()
    done = completed_phases()
    # 受け持つ Phase のどれかが完了したのにテストがない受入条件（Phase に属さないものも含む）
    uncovered = [n for n in missing if not phases.get(n) or phases[n] & done]
    pending = [n for n in missing if n not in uncovered]
    print(f"受入条件 {len(defined)} 件のうち {len(missing)} 件がテストの説明文に現れない")
    if pending:
        print("  未完了の Phase の受入条件：" + " ".join(f"AC-{n:03}（Phase {'・'.join(map(str, sorted(phases[n])))}）" for n in pending))
    if "--save" in sys.argv:
        TABLE.write_text(table, encoding="utf-8", newline="\n")
    elif read(TABLE) != table:
        sys.exit("test/Acceptance/Coverage.md が今のテストと違う（python ci/acceptance.py --save で書き直す）")
    if uncovered:
        sys.exit("完了した Phase（または Phase のない）受入条件にテストがない：" + " ".join(f"AC-{n:03}" for n in uncovered))


main()
