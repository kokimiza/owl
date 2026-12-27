"""Haskell の書き方の規約（CLAUDE.md 5・8）を機械的に確かめる。

コメント・文字列・文字のリテラルを取り除いてから、禁じた書き方を探す。
警告で捕まえられるもの（部分パターン・未使用の import など）は cabal.project の -Werror に任せ、
ここでは GHC が警告しない古い書き方と部分関数だけを見る。
性質テストの割合の確認が、足りないときに失敗になるかも見る。
あわせて、作業の段階（Phase）と作業番号（T19-07 など）をソースに書いていないかを、コメントも含めて見る。
段階の番号は作業計画（基本設計書 14 章・トラッカー）の都合で変わるので、ソースは要件 ID と設計書の節で参照する。
見つかれば場所と直し方を示して失敗する。
"""

import re
import sys
from pathlib import Path

EYRIE = [f"packages/eyrie/{sub}" for sub in ("core", "store", "src", "api", "testing", "test")] + ["packages/eyrie-comparison/test"]
ROOTS = ["src", "test", "bench", "app", "packages/steady", *EYRIE]
# テストは、パスキーの署名を作るために楕円曲線の整数の計算だけを使う
SHIPPED = ["src", "app", *(d for d in EYRIE if not d.endswith("test"))]
CHECKS = ["test", "bench", *(d for d in EYRIE if d.endswith("test"))]
STEADY = "Steady.* を使う（crypton の純粋な計算は、複数のコアが同時に求めると誤った値を返すことがある。設計書 9.8.1）"

UTF8 = "Steady.Utf8 を使う（長いものの検査が途中で止められると、UTF-8 でないものを正しいと答えることがある。設計書 9.8.1）"

SYMBOL = r"!#$%&*+./<=>?@\\^|~:-"

# (名前, 正規表現, 直し方, 対象のフォルダ（None ならすべて）)
RULES = [
    ("mapM_", r"\bmapM_\b", "traverse_ を使う", None),
    ("forM_", r"\bforM_\b", "for_ を使う", None),
    ("sequence_", r"\bsequence_\b", "sequenceA_ を使う", None),
    ("return", r"\breturn\b", "pure を使う", None),
    ("foldl", r"\bfoldl\b(?!['1])", "foldl' を使う", None),
    ("import qualified", r"^import\s+qualified\b", "import M qualified と書く", None),
    ("!!", rf"(?<![{SYMBOL}])!!(?![{SYMBOL}])", "添字で取り出さない（Map・zip・NonEmpty などで全域に書く）", None),
    ("fromJust", r"\bfromJust\b", "maybe・case で Nothing を扱う", None),
    ("undefined", r"\bundefined\b", "値を返す", None),
    (
        "withCurrentDirectory",
        r"\b(withCurrentDirectory|setCurrentDirectory)\b",
        "作業フォルダはプロセス全体で共有するので変えない（並列の処理の相対パスが壊れる）。パスを引数で渡す",
        None,
    ),
    ("nub", r"\bnub\b", "nubOrd か Set を使う（nub は二乗）", None),
    (
        "head/tail/init/last",
        r"(?<![\w.'])(head|tail|init|last)\b(?!')",
        "NonEmpty・パターン・foldl' などの全域な書き方にする",
        None,
    ),
    (
        "deriving",
        r"\bderiving\s+(?!stock\b|newtype\b|anyclass\b|via\b|instance\b)",
        "deriving stock・newtype・anyclass を明示する",
        None,
    ),
    ("crypton", r"^import\s+Crypto\.(?!(Random|Error)\b)", STEADY, SHIPPED),
    ("crypton", r"^import\s+Crypto\.(?!(Random|Error|PubKey\.ECC\.(Prim|Types|ECDSA))\b)", STEADY, CHECKS),
    ("decodeUtf8", r"(?<!\bUtf8\.)\b(decodeUtf8|isValidUtf8)", UTF8, SHIPPED),
    ("error", r"\berror\b", "Either で失敗を返す（業務判断の層で error を使わない）", ["src/Domain", "src/Application", "src/Query"]),
]


def strip(source: str) -> str:
    """コメント・文字列・文字のリテラルを空白に置き換える（行の位置は保つ）。"""
    out = []
    i = 0
    n = len(source)
    depth = 0
    while i < n:
        c = source[i]
        if depth:
            if source.startswith("{-", i):
                depth += 1
                out.append("  ")
                i += 2
            elif source.startswith("-}", i):
                depth -= 1
                out.append("  ")
                i += 2
            else:
                out.append("\n" if c == "\n" else " ")
                i += 1
            continue
        if source.startswith("{-", i):
            depth = 1
            out.append("  ")
            i += 2
            continue
        if source.startswith("--", i):
            j = i
            while j < n and source[j] == "-":
                j += 1
            prev = source[i - 1] if i else " "
            if (j >= n or source[j] not in SYMBOL) and prev not in SYMBOL:
                while i < n and source[i] != "\n":
                    out.append(" ")
                    i += 1
                continue
        if c == '"':
            out.append(" ")
            i += 1
            while i < n and source[i] != '"':
                if source[i] == "\\" and i + 1 < n:
                    out.append("\n" if source[i + 1] == "\n" else " ")
                    out.append(" ")
                    i += 2
                    continue
                out.append("\n" if source[i] == "\n" else " ")
                i += 1
            out.append(" ")
            i += 1
            continue
        if c == "'" and (i == 0 or not (source[i - 1].isalnum() or source[i - 1] in "_'")):
            m = re.match(r"'(\\[^']+|[^'\\\n])'", source[i:])
            if m:
                out.append(" " * len(m.group(0)))
                i += len(m.group(0))
                continue
        out.append(c)
        i += 1
    return "".join(out)


def check(path: Path) -> list[str]:
    text = strip(path.read_text(encoding="utf-8"))
    posix = path.as_posix()
    found = []
    for number, line in enumerate(text.splitlines(), 1):
        for name, pattern, fix, scope in RULES:
            if scope and not any(posix.startswith(s + "/") for s in scope):
                continue
            if re.search(pattern, line):
                found.append(f"{posix}:{number}: {name} → {fix}")
    return found


# 割合の確認（cover）は、checkCoverage がなければ足りなくても警告するだけで落ちない（設計書 13.18）
PROPERTY = re.compile(r"^( +)it\b.*?(?=^ *(?:it|describe)\b|\Z)", re.S | re.M)


def check_coverage(path: Path) -> list[str]:
    text = strip(path.read_text(encoding="utf-8"))
    return [
        f"{path.as_posix()}:{text.count(chr(10), 0, m.start()) + 1}: cover → checkCoverage で割合の不足を失敗にする"
        for m in PROPERTY.finditer(text)
        if re.search(r"\bcover\s+\d", m.group(0)) and "checkCoverage" not in m.group(0)
    ]


# 作業計画の用語は、コメント・文字列（テスト名）・モジュール名のどこにも書かない
PLAN_ROOTS = [("src", "*.hs"), ("test", "*.hs"), ("bench", "*.hs"), ("app", "*.hs"), ("proto", "*.proto")]
PLAN_ROOTS += [(root, "*.hs") for root in EYRIE]
PLAN_ROOTS += [(str(d / sub), "*.rs") for d in Path("crates").glob("*") for sub in ("src", "tests", "benches")]
PLAN_TERM = re.compile(r"(?i:phase)\s*\d+|\bT\d{1,2}-\d{2}\b")


def check_plan_terms(path: Path) -> list[str]:
    posix = path.as_posix()
    found = []
    if PLAN_TERM.search(posix):
        found.append(f"{posix}: 作業計画の用語 → ファイル名を内容で付ける")
    for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if PLAN_TERM.search(line):
            found.append(f"{posix}:{number}: 作業計画の用語 → 要件 ID・設計書の節で参照する")
    return found


def main() -> int:
    paths = sorted(p for root in ROOTS for p in Path(root).rglob("*.hs"))
    found = [f for p in paths for f in check(p)]
    found += [f for p in paths if "test" in p.parts for f in check_coverage(p)]
    planned = sorted(p for root, glob in PLAN_ROOTS if Path(root).is_dir() for p in Path(root).rglob(glob))
    found += [f for p in planned for f in check_plan_terms(p)]
    for f in found:
        print(f)
    print(f"Haskell の書き方：{len(paths)} ファイル、違反 {len(found)} 件")
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
