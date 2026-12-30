# 2 台の結合テスト（test/e2e）の端末。Linux で owl・hushway・shittaka を作り、別々のコンテナで動かす。
# ツールチェーンは cabal.project・cabal.project.freeze・crates/rust-toolchain.toml と同じ版に固定する。

FROM ubuntu:24.04 AS build
ARG GHC=9.14.1
ARG CABAL=3.18.2.0
ENV DEBIAN_FRONTEND=noninteractive \
    PATH=/root/.ghcup/bin:/root/.cargo/bin:$PATH
RUN apt-get update && apt-get install -y --no-install-recommends \
        build-essential curl ca-certificates git pkg-config cmake clang libclang-dev \
        libgmp-dev libffi-dev libncurses-dev zlib1g-dev libsecret-1-dev libglib2.0-dev \
    && rm -rf /var/lib/apt/lists/*
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org \
        | BOOTSTRAP_HASKELL_NONINTERACTIVE=1 BOOTSTRAP_HASKELL_MINIMAL=1 sh \
    && ghcup install ghc "$GHC" --set && ghcup install cabal "$CABAL" --set
RUN curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal --default-toolchain none

WORKDIR /src
# Rust：ツールチェーンと依存を先に取り、ソースの変更でやり直さない
COPY crates/rust-toolchain.toml crates/Cargo.toml crates/Cargo.lock crates/clippy.toml crates/rustfmt.toml crates/
COPY crates/hushway crates/hushway
COPY crates/shittaka crates/shittaka
RUN --mount=type=cache,target=/root/.cargo/registry \
    --mount=type=cache,target=/src/crates/target \
    cd crates && cargo build --locked --release -p hushway -p shittaka \
    && mkdir -p /out && cp target/release/hushway target/release/shittaka /out/

# Haskell：依存を先に作る（テストとベンチも作り、Linux の分岐の警告をここで捕まえる）
COPY cabal.project cabal.project.freeze owl.cabal ./
COPY packages/steady packages/steady
COPY packages/eyrie packages/eyrie
RUN --mount=type=cache,target=/root/.cache/cabal \
    --mount=type=cache,target=/root/.local/state/cabal \
    cabal user-config init && sed -i "s|http://hackage.haskell.org/|https://hackage.haskell.org/|" /root/.config/cabal/config && \
    cabal update && cabal build --only-dependencies lib:owl
COPY app app
COPY cbits cbits
COPY data data
COPY rules rules
COPY messages messages
COPY src src
COPY test test
COPY bench bench
COPY CHANGELOG.md ./
RUN --mount=type=cache,target=/root/.cache/cabal \
    --mount=type=cache,target=/root/.local/state/cabal \
    --mount=type=cache,target=/src/dist-newstyle \
    cabal build all -j16 && cp "$(cabal list-bin exe:owl)" /out/owl

FROM ubuntu:24.04
ENV DEBIAN_FRONTEND=noninteractive
# 鍵の置き場（Secret Service）：gnome-keyring を D-Bus のセッションで動かす（entrypoint.sh）
RUN apt-get update && apt-get install -y --no-install-recommends \
        libgmp10 libffi8 libsecret-1-0 libglib2.0-0 gnome-keyring dbus iproute2 \
    && rm -rf /var/lib/apt/lists/*
# 同梱のデータ（法令の規則・語彙）は実行ファイルの祖先のフォルダから探される（Infrastructure.DataFile）
COPY --from=build /out/ /opt/owl/bin/
COPY rules /opt/owl/rules
COPY data /opt/owl/data
COPY --chmod=755 docker/e2e/entrypoint.sh /usr/local/bin/entrypoint.sh
ENV PATH=/opt/owl/bin:$PATH \
    DBUS_SESSION_BUS_ADDRESS=unix:path=/run/owl-bus \
    OWL_LANG=en
WORKDIR /root
ENTRYPOINT ["/usr/local/bin/entrypoint.sh"]
