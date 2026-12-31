# owl（Haskell）と hushway・shittaka（Rust）をまとめてビルド・テスト・検査する（CLAUDE.md 2）。

set windows-shell := ["pwsh", "-NoLogo", "-NoProfile", "-Command"]

cargo_manifest := "crates/Cargo.toml"
python := if os() == "windows" { "python" } else { "python3" }

# owl が起動する hushway・shittaka（開発中はビルドしたものを使う）
export OWL_HUSHWAY := justfile_directory() / "crates" / "target" / "debug" / ("hushway" + if os() == "windows" { ".exe" } else { "" })
export OWL_SHITTAKA := justfile_directory() / "crates" / "target" / "debug" / ("shittaka" + if os() == "windows" { ".exe" } else { "" })

# 検査のスクリプトの日本語の出力を、Windows でも UTF-8 にする
export PYTHONUTF8 := "1"

# hushway・shittaka を先にビルドする（owl の結合テストが起動する）。
# ベンチはここでは作らない（設計書 13.17。計測は just bench が作る）
build: companions
    cabal build all --disable-benchmarks

companions:
    cargo build --locked --manifest-path {{cargo_manifest}} -p hushway -p shittaka

# owl-test は build-tool-depends で owl 本体も作る。
test output="default": companions
    cargo nextest run --locked --manifest-path {{cargo_manifest}}
    cargo test --doc --locked --manifest-path {{cargo_manifest}}
    cabal test all --disable-benchmarks {{if output == "direct" { "--test-show-details=direct" } else { "" }}}

# 編集中の Haskell のテストだけを名前で選ぶ。全件は just test。
focus $pattern: companions
    cabal test owl:owl-test --disable-benchmarks --test-show-details=direct --test-option=--match --test-option="{{if os() == "windows" { "$env:pattern" } else { "$pattern" }}}"

lint:
    cargo fmt --manifest-path {{cargo_manifest}} --check
    cargo clippy --manifest-path {{cargo_manifest}} --all-targets --locked -- -D warnings
    {{python}} ci/cargo_audit.py
    {{python}} ci/advisories.py
    {{python}} ci/requirements.py
    {{python}} ci/acceptance.py
    {{python}} ci/test_style.py
    {{python}} ci/style.py
    {{python}} ci/tracker.py
    {{python}} ci/search_index.py
    fourmolu --mode check src test app bench packages

# 実行時間と割り当て量の計測（CLAUDE.md 8 の REFACTOR）。各ベンチは 30 秒で打ち切る。
# 打ち切りは実時間で数えるので、計測も実時間（wall）にそろえる。CPU 時間で測ると、
# 端末が混んでいるときに tasty-bench が打ち切り前に計測を終えられず TIMEOUT になる
# オプションは --benchmark-option で一つずつ渡す（--benchmark-options の引用符は Windows でそのまま渡る）
bench_run := "cabal bench owl-bench -v0 --benchmark-option=--time-mode --benchmark-option=wall"

bench:
    {{bench_run}}

# 規模 S（確定仕訳 10,000 件）の性能を目標と比べる（設計書 12.4。帳簿の生成に数分かかる）
scale *args:
    cabal bench owl-scale --benchmark-options="{{args}}"

# GREEN の時点の計測を保存する。名前に PATTERN を含むベンチだけを測り、その行だけを置き換える（省略すると全件）。
# ベンチは 1 件ずつ別のプロセスで測る（同じプロセスで続けて測ると、互いの影響で割り当て量が数倍ぶれる）
bench-save pattern="":
    {{python}} bench/run.py bench/partial.csv "{{pattern}}"
    {{python}} bench/compare.py --merge bench/green.csv bench/partial.csv

# REFACTOR 後に GREEN と比べる：実行時間が 20% 以上遅い、割り当て量が 5% 以上多い、または打ち切られて結果がないと失敗する。
# 名前に PATTERN を含むベンチだけを比べる（省略すると全件）
bench-compare pattern="":
    {{python}} bench/compare.py --clear bench/refactor.csv
    -{{python}} bench/run.py bench/refactor.csv "{{pattern}}"
    {{python}} bench/compare.py bench/green.csv bench/refactor.csv 5 "{{pattern}}"

# 2 台と 10 台の結合テスト（Docker の Linux コンテナを実 QUIC と mDNS でつなぐ。test/e2e/{two,ten}_peers.py）
e2e-image:
    docker build -f docker/e2e/Dockerfile -t owl-e2e .

e2e: e2e-image
    {{python}} test/e2e/two_peers.py
    {{python}} test/e2e/ten_peers.py

# CI と同じ検査（ベンチは比較せず、すべて動くことを確かめる）
ci: lint test bench

# owl を起動する（引数はそのまま渡す。例：just run --dial 192.168.1.20:4433 books）
run *args: build
    cabal run owl -- {{args}}

# 配布用に owl・hushway・shittaka を dist/ へ同じフォルダで集める（単体では explore・同期が使えない）
dist:
    cargo build --locked --release --manifest-path {{cargo_manifest}} -p hushway -p shittaka
    cabal build exe:owl
    {{python}} ci/dist.py
