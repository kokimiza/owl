"""ベンチを 1 件ずつ別のプロセスで測り、結果を一つの CSV にまとめる。

使い方：python bench/run.py OUT.csv [PATTERN]
    名前に PATTERN を含むベンチだけを測る（省略すると全件）。

同じプロセスで続けて測ると、前に走ったベンチが残したヒープや共有の評価の影響で、
同じコードでも割り当て量が数倍ぶれる。ベンチごとにプロセスを分けて、互いの影響をなくす。
打ち切られた・失敗したベンチは CSV に行が残らない（compare.py が「結果なし」として失敗にする）。
"""

import csv
import io
import os
import subprocess
import sys
import tempfile

OPTIONS = ["--time-mode", "wall"]
# tasty-bench の --timeout は使わない。打ち切りが近づくと繰り返しを減らして測り終えるため、
# 初回だけの評価が平均に混ざって割り当て量が数倍になる。止まらないベンチはプロセスごと打ち切る。
LIMIT_SECONDS = 120


def executable():
    subprocess.run(["cabal", "build", "owl-bench", "-v0"], check=True)
    return subprocess.run(
        ["cabal", "list-bin", "owl-bench"], check=True, capture_output=True, text=True
    ).stdout.strip()


def main():
    out = sys.argv[1]
    pattern = sys.argv[2] if len(sys.argv) > 2 else ""
    exe = executable()
    names = [
        n
        for n in subprocess.run(
            [exe, "--list-tests"], check=True, capture_output=True, text=True, encoding="utf-8"
        ).stdout.splitlines()
        if n.strip() and pattern in n
    ]
    header, rows = None, []
    with tempfile.TemporaryDirectory() as tmp:
        part = os.path.join(tmp, "one.csv")
        for i, name in enumerate(names, 1):
            print(f"[{i}/{len(names)}] {name}", flush=True)
            if os.path.exists(part):
                os.remove(part)
            # 名前の完全一致で 1 件だけを選ぶ
            try:
                subprocess.run(
                    [exe, *OPTIONS, "-p", f'$0 == "{name}"', "--csv", part],
                    check=False,
                    timeout=LIMIT_SECONDS,
                )
            except subprocess.TimeoutExpired:
                print(f"  {LIMIT_SECONDS} 秒で打ち切った（結果なし）", flush=True)
                continue
            if not os.path.exists(part):
                continue
            with open(part, newline="", encoding="utf-8") as f:
                reader = csv.reader(f)
                header = next(reader)
                rows.extend(reader)
    if header is None:
        sys.exit("測れたベンチがない")
    with open(out, "w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f)
        writer.writerow(header)
        writer.writerows(rows)


main()
