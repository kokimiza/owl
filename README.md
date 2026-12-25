# OWL

**Accounting you can explain.** 証憑から数字まで、理由が追える会計。

OWL は、ローカルファーストな会計ソフトウェアです。帳簿はあなたの端末のフォルダにあり、中央のサーバーを持ちません。同じ LAN の端末どうしで直接同期します。どの数字も、構成要素・由来の記録・適用した方針や規則・取消や訂正の経緯まで辿れます。

- 対象：日本の個人事業者と小規模な事業者（日本円・複式簿記・発生主義）
- 画面：端末の中で動く TUI と、コマンドライン（CLI）
- 対応している処理の範囲は [`docs/accounting-scope.md`](docs/accounting-scope.md) を見てください。

## 特徴

- **説明できる数字**：`owl explain`・`owl trace`・`owl graph` で、残高や報告の数字の根拠を辿れます。
- **書き換えない記録**：確定した記録は変更せず、訂正は新しい記録として残します。`owl log` で誰がいつ何をなぜ変えたかを、`owl diff` で二つの時点の会計上の違いを確かめられます。
- **暗号化と署名**：帳簿はすべて暗号化・署名して保存します（[`docs/security.md`](docs/security.md)）。
- **中央を持たない同期**：同じ LAN の端末どうしで QUIC で同期し、競合のない分岐は自動で統合します。競合は自動で確定しません。
- **試してから決める**：`owl sandbox` で帳簿に影響を与えずに処理の結果を試し、`owl forecast` で資金繰りの見通しを確率と前提付きで見られます。
- **法定保存の評価**：電子取引データの保存要件・保存期間・検索要件を、出典付きの規則で評価します。評価は認定ではありません（[`docs/compliance.md`](docs/compliance.md)）。

## 構成

```mermaid
flowchart LR
    user(["利用者"])

    subgraph device["この端末"]
        owl["<b>owl</b>（Haskell）<br/>TUI・CLI<br/>会計・税務・法定保存の判断<br/>暗号と鍵"]
        book[("帳簿のフォルダ<br/>暗号化・署名した正本")]
        hushway["<b>hushway</b>（Rust）<br/>端末間の通信<br/>QUIC・mDNS"]
        shittaka["<b>shittaka</b>（Rust）<br/>探索・類似検索"]
    end

    other["同じ LAN の<br/>ほかの端末"]
    storage[("証憑の原本の保存先")]

    user --> owl
    owl <-->|読み書き| book
    owl <-->|"IPC（暗号化済みのデータだけ）"| hushway
    owl <-->|"IPC（検索用の最小限の射影だけ）"| shittaka
    hushway <-->|"QUIC で直接同期"| other
    owl <-->|"利用者が求めたときだけ"| storage
```

- **owl** が会計の判断と鍵を一手に持ちます。hushway と shittaka には、平文の帳簿も鍵も渡しません。
- **中央のサーバーはありません。** 同期は同じ LAN の端末どうしで直接行います。
- owl だけでも記帳はできます。同期と探索検索には、hushway と shittaka を owl と同じフォルダに置きます（`just dist` で集まります）。

## ビルド

必要なもの：GHC 9.14.1・cabal 3.18.2.0（[ghcup](https://www.haskell.org/ghcup/)）、Rust 1.100.1（`rust-toolchain.toml`）、[just](https://github.com/casey/just)。

```
just build     # owl・hushway・shittaka をビルドする
just test      # テスト
just dist      # 配布用に dist/ へ集める
```

## 使い方

```
owl init books --name shop --entity "屋号" --fy-start 2027-01-01 \
  --office-name 本店 --office-address 東京都 --office-opened-on 2027-01-01
cd books
owl                 # TUI を開く（取引の記録・仕訳の一覧・財務画面・マスタ）
owl status          # 帳簿の状態と、次にすること
owl doctor          # 環境の診断（同伴の実行ファイル・鍵・残ったロックなど）と直し方
owl log             # 変更履歴
owl find --amount 198000                     # 金額・科目・取引先・摘要で探す
owl review          # 未確定の記録と、確定するコマンド
owl report tb --period 2027-01               # 試算表（bs・pl・journal・ledger も）
owl explain balance 1111 --as-of 2027-03-31
owl export journal --format csv --out journal.csv
owl backup ../backups
```

`owl init` は**復旧コード（24 語）を一度だけ表示します。** 必ず書き留めてください。復旧コードとすべての端末を失うと、帳簿は誰にも復号できません。

コマンドの一覧は `owl --help`、詳しくは基本設計書 [11 章](docs/design/11-cli.md) にあります。

## 触ってみる

新しい帳簿に取引を 3 件記録して、数字の理由を辿ってみます。以下の出力は、この手順を実際に実行したものです。ID・時刻は実行のたびに変わります。長い行の末尾は `…` で省いています。

**1. 記録する**：事実・判断・仕訳を一度に記録し、確定させます。

```
$ owl add 仕入 --date 2027-01-10 --desc "ノート PC の購入" --line 1111:dr:198000 --line 2012:cr:198000 \
    --treatment 有形固定資産計上 --reason "事業用の機材として資産計上"
事実 EVT-8f723a6b・判断 DEC-8f723a6c・仕訳 JE-8f723a6d を記録しました（確定済み）。
$ owl add 売上 --date 2027-01-20 --desc "Web 制作の売上" --line 1011:dr:330000 --line 4001:cr:330000 \
    --treatment 収益計上 --reason "納品済み"
$ owl add 仕入 --date 2027-01-25 --desc "プリンタのインク" --line 5110:dr:4400 --line 1011:cr:4400 \
    --treatment 費用計上 --reason "消耗品"
```

**2. 残高に理由を聞く**：残高を作った明細・適用した方針・記録した Tx に加え、足りない根拠まで示します。

```
$ owl explain balance 1011 --as-of 2027-01-31
1011 現金 金額 JPY 325600
時点 2027-01-31
寄与明細
  - JE-817a5545/1 2027-01-20 JPY 330000 方針 owl-jp-ifrs-oriented@1 記録 Tx TX-817a5542
  - JE-3e3a1987/2 2027-01-25 JPY -4400 方針 owl-jp-ifrs-oriented@1 記録 Tx TX-3e3a1984
不足している根拠
  - 証憑未登録（未調査）
```

**3. 由来を辿る**：仕訳から、会計判断・経済的事実・会計方針へ遡ります（`--down` で逆向き、`owl graph` で前後の両方）。

```
$ owl trace JE-3e3a1987 --up
JE-3e3a1987 仕訳 プリンタのインク 確定 JPY 4400 2027-01-25 記録 Tx TX-3e3a1984
  - 由来 JE-3e3a1987 -> DEC-3e3a1986 日付 2027-01-25 記録 Tx TX-3e3a1984
  DEC-3e3a1986 会計判断 認識 費用 有効 JPY 4400 2027-01-25 記録 Tx TX-3e3a1984 証憑未登録（未調査）
    - 認識 DEC-3e3a1986 -> EVT-3e3a1985 JPY 4400 日付 2027-01-25 記録 Tx TX-3e3a1984
    EVT-3e3a1985 経済的事実 プリンタのインク 有効 JPY 4400 2027-01-25 記録 Tx TX-3e3a1984 証憑未登録（未調査）
    - 適用方針 DEC-3e3a1986 -> owl-jp-ifrs-oriented@1 日付 2027-01-25 記録 Tx TX-3e3a1984
    owl-jp-ifrs-oriented@1 会計方針 owl-jp-ifrs-oriented@1 有効 2027-01-01 記録 Tx TX-2ba5169c
```

**4. 取り消す**：元の仕訳は消さず、取消の仕訳を新しく記録します。同じ仕訳の二度目の取消は、規則（J8）で拒否します。

```
$ owl reverse JE-3e3a1987 --date 2027-01-31 --reason "金額の誤り"
仕訳を取り消しました：JE-1e887106
$ owl reverse JE-3e3a1987 --date 2027-01-31 --reason "もう一度"
帳簿が変更を受け付けませんでした。何も記録していません：
[E-JNL-007] 仕訳 JE-3e3a1987 は仕訳 JE-1e887106 で取消済みです。
  理由：仕訳の取消は一度だけです（J8）。
  直し方：必要なら、取消の仕訳のほうを訂正してください。
$ owl trace JE-1e887106 --up
JE-1e887106 仕訳 プリンタのインク 確定 JPY 4400 2027-01-31 記録 Tx TX-1e887105 会計判断がない（手動仕訳または開始残高）
  - 取消 JE-1e887106 -> JE-3e3a1987 日付 2027-01-31 理由 金額の誤り 記録 Tx TX-1e887105
  JE-3e3a1987 仕訳 プリンタのインク 確定 JPY 4400 2027-01-25 記録 Tx TX-3e3a1984
    - 由来 JE-3e3a1987 -> DEC-3e3a1986 …
```

**5. 過去の時点で聞く**：取消の前の日付で聞けば、その時点の残高と根拠が返ります。

```
$ owl explain balance 1011 --as-of 2027-01-26
1011 現金 金額 JPY 325600
時点 2027-01-26
```

（取消の後の 2027-01-31 で聞くと `JPY 330000` になり、寄与明細に取消の明細 `JE-1e887106/2` が加わります。）

**6. 誰がいつなぜ変えたか**：Tx ごとに、親・変更の内容・理由が並びます。

```
$ owl log
…
TX-1e887105  2026-12-24T05:12:31.22137216+00:00  owner  端末 01a2a677-0dca-7cdb-8887-b507aad4f7c6
  親：TX-3e3a1984
  変更：JournalDrafted、JournalPosted
  理由：金額の誤り
  対象：JE-3e3a1987、JE-1e887106
```

**7. 検査する・書き出す**：`owl check` はすべての保存オブジェクトを復号して署名を検証し、最初から再生します。`owl export all` は帳簿の写しを JSON で書き出し、省いたものを明記します。書き出し先は帳簿のフォルダの外に限ります。

```
$ owl check
帳簿を読み込み、再生しました：Tx 5 件、末端 1 件。
$ owl export all --out ../all.json
../all.json に書きました。
このファイルは OWL 帳簿の写しであり、正本ではありません。
警告：出力は平文で、暗号化されません。摘要・取引先名・金額・証憑のメタデータを含むことがあります。置き場所を確認してください。
欠落：証憑の原本と所在（調査向けの一式は owl compliance export を使ってください）。
省略：証憑の原本の保存先（封をした所在・保管者の名前）。この端末の owl storage で確かめてください。
```

`owl status` は、証憑のない仕訳の数や次にすること（証憑を付けるか、ない理由を記録する、など）を示します。

## 端末を増やす

```
owl peer invite            # 今の端末で招待コードを表示する
owl peer join <コード>      # 新しい端末で参加する（両方に同じ指紋が表示されるので見比べて承認する）
owl sync start             # 同期を始める
```

## 文書

| 文書 | 内容 |
| --- | --- |
| [要件定義書](docs/requirements/README.md) | 何を作るか |
| [基本設計書](docs/design/README.md) | どう作るか |
| [データ形式](docs/data-format.md) | 正本・Envelope・IPC の形式 |
| [会計処理の範囲](docs/accounting-scope.md) | 対応・未対応の会計処理、IFRS との関係 |
| [法定保存](docs/compliance.md) | 評価の範囲、規則の確認状態、認定ではないこと |
| [セキュリティ](docs/security.md) | 脅威と限界、鍵と復旧コード |
| [バックアップ](docs/backup.md) | バックアップと復元 |
| [例外的な削除](docs/redaction.md) | 削除の手順と、消せない写し |
| [既知の問題](docs/known-issues.md) | 未対応・制約 |
| [変更履歴](CHANGELOG.md) | 版ごとの変更 |

## ライセンス

[Apache License 2.0](LICENSE)
