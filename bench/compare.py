"""GREEN と REFACTOR 後の計測（tasty-bench の CSV）を比べる・GREEN の一部を置き換える。

使い方：
  python bench/compare.py bench/green.csv bench/refactor.csv [割り当て量の許容 %] [PATTERN]
      実行時間が 20% 以上遅い、割り当て量が許容を超えて多い、または GREEN にあって名前に PATTERN を
      含むのに結果のない（打ち切られた・消えた）ベンチがあれば失敗する。
  python bench/compare.py --merge bench/green.csv bench/partial.csv
      partial の行で green の同じ名前の行を置き換え、新しい名前は足す。green がなければ作る。
  python bench/compare.py --clear bench/refactor.csv
      前の計測の結果を消す。
Peak Memory はプロセス全体の最大値なので比べない。
"""

import csv
import os
import sys

SLOWER_LIMIT = 20.0


def rows(path):
    with open(path, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        return reader.fieldnames, {row["Name"]: row for row in reader}


def merge(green_path, partial_path):
    fields, partial = rows(partial_path)
    # 初めて保存する端末には、置き換える前の計測がない
    green = rows(green_path)[1] if os.path.exists(green_path) else {}
    green.update(partial)
    with open(green_path, "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=fields)
        writer.writeheader()
        writer.writerows(green[name] for name in sorted(green))
    print(f"{len(partial)} 件を {green_path} に保存した")


def change(before, after):
    return (after - before) * 100 / before if before else 0.0


def compare(green_path, after_path, limit, pattern):
    _, before = rows(green_path)
    _, after = rows(after_path)
    problems = []
    for name in sorted(before.keys() & after.keys()):
        time = change(float(before[name]["Mean (ps)"]), float(after[name]["Mean (ps)"]))
        alloc = change(int(before[name]["Allocated"]), int(after[name]["Allocated"]))
        marks = [m for m, bad in (("SLOWER", time > SLOWER_LIMIT), ("MORE-ALLOC", alloc > limit)) if bad]
        print(f"time {time:+7.1f}%  alloc {alloc:+7.1f}%  {name} {' '.join(marks)}")
        if marks:
            problems.append(name)
    missing = sorted(n for n in before.keys() - after.keys() if pattern in n)
    for name in missing:
        print(f"  結果なし（打ち切り・消失）：{name}")
    for name in sorted(after.keys() - before.keys()):
        print(f"  GREEN にない：{name}")
    if problems or missing:
        print(f"悪化 {len(problems)} 件、結果なし {len(missing)} 件")
        sys.exit(1)


def main():
    if sys.argv[1] == "--clear":
        # 前の計測の結果を消す（計測が失敗したときに古い結果と比べないため）
        if os.path.exists(sys.argv[2]):
            os.remove(sys.argv[2])
    elif sys.argv[1] == "--merge":
        merge(sys.argv[2], sys.argv[3])
    else:
        limit = float(sys.argv[3]) if len(sys.argv) > 3 else 5.0
        pattern = sys.argv[4] if len(sys.argv) > 4 else ""
        compare(sys.argv[1], sys.argv[2], limit, pattern)


main()
