"""課題管理表（docs/tracker/README.md）の集計が、各 Phase の課題の行と食い違っていないかを確かめる。

「全体の状況」の表の課題数（完了/一部/未着手）と状態、各 Phase の見出しの状態を、
その Phase の表の行から数え直して比べる。状態は、すべて完了なら完了、すべて未着手なら未着手、ほかは一部。
各行は 6 欄で、完了なら「残り・未検証」が「—」、一部ならそれが「—」でなく、未着手なら「完了範囲」が「—」であることも確かめる
（残りがあるのに完了と表示しない）。食い違えば場所を示して失敗する。
"""

import re
import sys
from collections import Counter
from pathlib import Path

TRACKER = Path("docs/tracker/README.md")
STATES = ("完了", "一部", "未着手")


def derived(counts: Counter) -> str:
    total = sum(counts.values())
    if counts["完了"] == total:
        return "完了"
    if counts["未着手"] == total:
        return "未着手"
    return "一部"


def contradiction(line: str) -> str | None:
    """課題の行の状態と、完了範囲・残りの欄の食い違い。"""
    cells = [c.strip() for c in re.split(r"(?<!\\)\|", line)[1:-1]]
    if len(cells) != 6:
        return f"{cells[0]}: 欄が 6 でなく {len(cells)}（表の中の縦棒は \\| と書く）"
    task, _, state, finished, rest, _ = cells
    if state == "完了" and (finished == "—" or rest != "—"):
        return f"{task}: 完了なのに、完了範囲がないか、残りがある"
    if state == "一部" and rest == "—":
        return f"{task}: 一部なのに、残りがない"
    if state == "未着手" and finished != "—":
        return f"{task}: 未着手なのに、完了範囲がある"
    return None


def main() -> int:
    text = TRACKER.read_text(encoding="utf-8")
    overview = {}
    for m in re.finditer(r"^\| (\d+) \| [^|]* \| [^|]* \| (\S+) \| (\d+)（(\d+)/(\d+)/(\d+)） \|$", text, re.M):
        phase, state, total, *each = m.groups()
        overview[phase] = (state, int(total), tuple(int(n) for n in each))
    sections = {}
    for m in re.finditer(r"^## Phase (\d+)：.*（(\S+)）$", text, re.M):
        phase, state = m.groups()
        rest = text[m.end():]
        end = re.search(r"^## ", rest, re.M)
        body = rest[: end.start()] if end else rest
        rows = re.findall(r"^\| T\d+-\d+ \| [^|]* \| (\S+) \|", body, re.M)
        sections[phase] = (state, Counter(rows))
    problems = [p for line in re.findall(r"^\| T\d+-\d+ \|.*$", text, re.M) if (p := contradiction(line))]
    for phase in sorted(set(overview) | set(sections), key=int):
        if phase not in overview or phase not in sections:
            problems.append(f"Phase {phase}: 全体の状況と節の片方にしかない")
            continue
        state, total, each = overview[phase]
        heading, counts = sections[phase]
        unknown = set(counts) - set(STATES)
        if unknown:
            problems.append(f"Phase {phase}: 決められていない状態 {sorted(unknown)}")
        actual = tuple(counts[s] for s in STATES)
        if (total, each) != (sum(actual), actual):
            problems.append(f"Phase {phase}: 全体の状況は {total}（{'/'.join(map(str, each))}）、行は {sum(actual)}（{'/'.join(map(str, actual))}）")
        if state != derived(counts):
            problems.append(f"Phase {phase}: 全体の状況の状態は {state}、行からは {derived(counts)}")
        if heading != derived(counts):
            problems.append(f"Phase {phase}: 見出しの状態は {heading}、行からは {derived(counts)}")
    for p in problems:
        print(p)
    print(f"課題管理表：{len(sections)} Phase、食い違い {len(problems)} 件")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
