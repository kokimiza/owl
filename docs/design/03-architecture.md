# 3. アーキテクチャ

## 3.1. プロセス構成

```
owl（Haskell）                 会計・税務・法定保存の判断、受信データの検証と正本への昇格、暗号鍵の管理
  owl <コマンド>               CLI。コマンドごとに起動し、正本へ直接書く
  owl serve                    同期の間だけ常駐する。hushway を子プロセスとして起動する
    ⇅ IPC（Protocol Buffers・版付き。Unix Domain Socket／Windows Named Pipe。同じ利用者・起動した子プロセスに限定）
hushway（Rust）     QUIC（quiche・ALPN owl/1）・mDNS・Gossip・Anti-Entropy・転送・帯域制御、ファイル探索
shittaka（Rust）    探索・類似検索（Qdrant Edge）。Haskell が作る最小限の検索用射影だけを受け取り、
                    候補の識別子・スコア・索引の鮮度だけを返す（要件定義 8.31、DEC-041）
```

- hushway には、平文の会計データ・証憑、データを復号できる鍵、端末の身元を表す鍵を渡さない。例外は通信路専用の使い捨ての TLS 鍵だけである（NFR-SEC-011）。shittaka については DEC-041 の範囲に限る例外として、Haskell が作る最小限の検索用射影だけを保護付き IPC で渡す。鍵・正本・原本・所在は渡さず、平文をディスクとログに残さない。
- Rust のプロセスに会計・税務・法定保存の判断を実装しない。Rust のプロセスが止まっても記帳を続けられる（FR-DST-002）。
- 詳細は 9.9（プロセスと IPC）、9.10（P2P 通信）、9.11（同期）。

## 3.2. レイヤ構成（Haskell）

```
┌──────────────────────────────────────────────────────────────┐
│ Interface (CLI・TUI)     引数解析・入力欄・表示・終了コード         │
│   Interface.*                                              │
└──────────┬──────────────────────────────────┬────────────────┘
           │                                  │
┌──────────▼───────────────────┐ ┌────────────▼───────────────┐
│ Application（書き込み側の入口） │ │ Query（読み取り側の入口と      │
│   Application.Command.*   │ │ 読み取りモデル）               │
│   Application.Port.*      │ │   Query.*               │
│ 状態 → 解決 → decide → Tx    │ │ 射影・検索・集計・説明          │
└──────┬───────────────┬───────┘ └──────┬──────────────────────┘
       │               │                │
┌──────▼───────────────┴────┐  ┌────────▼─────────────────────────┐
│ Domain（純粋）              │◄─┤ Infrastructure（IO）                │
│   Domain.*             │  │   Infrastructure.*            │
│ 集約・decide・applyEvent・  │  │ Canonical Store・暗号と鍵・         │
│ ドメインサービス・規則の評価  │  │ Storage Provider・IPC・索引・       │
│                            │  │ 乱数・時計                           │
└────────────────────────────┘  └───────────────────────────────────┘
```

依存規則：

- Command と Query の入口（ハンドラ）はどちらも Domain の外にある。Command 側の業務判断はドメイン層だけが担う。ハンドラは受け取った状態でリクエストを解決し、ドメインの判断を一つの Tx（イベント列と新しい状態）にまとめて返すだけで、業務規則も IO も持たない。
- Domain は他のどの層も import しない。IO・例外・ファイル・ネットワーク・プロセス・時計・乱数・外部ツールを持たない。必要な値（現在時刻、生成した ID、法令の規則、保存先の確認結果）は引数で受け取る。
- 書き込み側は読み取りモデルに依存しない。読み取りモデルは書き込み側のイベントにだけ依存する。
- Infrastructure は Domain の型（イベント・識別子）を符号化・復号するために Domain を参照する。
- Interface は Application と Query を呼び、結果を表示に変換する。Infrastructure のうち Interface が使うのは IO の外殻 `Infrastructure.OpenBook` だけで、保存データへのアクセス（`Store.*`）を直接使わない。

永続化について（Functional Core, Imperative Shell）：Domain・Application・Query は永続化を知らない。状態を引数で受け取り、結果（イベント列と新しい状態、読み取りモデル）を値で返す。読込と追記は外殻 `Infrastructure.OpenBook` が一度ずつ行い、保存データへのアクセスは `Infrastructure.Store.*`（DAO に相当）だけが行う。

```
Interface ──▶ OpenBook（IO の外殻）
                ├─ Store.Tx.loadBook        読込・復号・検証・再生（IO）
                ├─ Application のユースケース  状態 → Either AppError (Committed r)（純粋）
                └─ Store.Tx.appendTx        確定した Tx の原子的な追記（IO。末端の不一致なら拒否）
```

- Canonical Store の実装は一つなので、Application と Infrastructure の間にリポジトリのような抽象ポート（型クラス・関数のレコード）を置かない（D6）。内側の層に永続化の能力を持たせないことで、依存関係を逆転させる以前に、依存関係そのものを作らない。
- 複数の実装を持つものだけを関数のレコードにする（Storage Provider のアダプタ、9.12.1）。
- 純粋にしただけでは、読込から追記までの排他・原子性・同時更新は解決しない。これは外殻と `Store.*` の責務で、ロック・判断に使った末端の照合（E-STO-002）・一時ファイルからの名前の変更で守る（9.5）。
- 命名：`Store.*` の IO の関数は `load*`（読込）・`append*`（正本への追記）・`save*`（端末ごとのファイルの上書き）とし、内側の層の `find*`（受け取った状態の中の検索）と区別する。`*Repository` は同期の単位（帳簿）を指す語なので、永続化の名前に使わない。

## 3.3. 処理の流れ

更新コマンド：

```
owl <cmd>
  → 引数解析・リクエスト DTO の作成（Interface → Application.Port）
  → 短縮 ID の解決（Port.Resolve。曖昧なら拒否）
  → ロック取得（Infrastructure）
  → 状態の読込：キャッシュ＋未反映の Tx の復号・署名検証・再生（Infrastructure → Domain）
  → decide : … -> Command -> State -> Either [Error] [Event]（Domain）
  → --dry-run なら：影響確認を表示して終了（10.2）
  → Tx の作成・署名・暗号化・原子的な追加・Manifest の更新（Infrastructure、9.5）
  → ロック解放 → レスポンス DTO → 表示（Interface）
```

照会コマンド：

```
owl <query>
  → 読込・検証・再生（--at の指定時は指定した Tx の祖先だけ）
  → 射影・照会関数（Query、純粋）
  → 表示（根拠と、法令の規則の確認状態を必ず添える）
```

照会コマンドはロックを取得しない。書込は「一時ファイル → 名前の変更」で行うため、読込側が書きかけの Tx を読むことはない（9.5）。

## 3.4. モジュール構成

モノレポに Haskell の cabal パッケージと Rust の Cargo workspace（`crates/`）を置き、justfile でまとめる（`just build` / `just test` / `just lint` が cabal と cargo の両方を実行する）。

```
owl.cabal  cabal.project  cabal.project.freeze  fourmolu.yaml
justfile
proto/owl/ipc/v1/*.proto          -- IPC の定義（Haskell と Rust で共有）
messages/<コンテキスト>/<機能>/{en,ja}.json  -- 画面の文言の正本（11.7.2）
rules/jp/*.toml                   -- 法令の規則のデータ（6.19）
app/Main.hs
src/
  Interface/                      -- CLI と TUI：引数解析・表示・文言・終了コード・実行時例外の最上位捕捉
    Controller/<コンテキスト>/<ユースケース>.hs  -- 入力欄 → リクエスト DTO → ユースケース（11.7）
    Controller/{Form,Keys,Subject}.hs           -- 入力欄の読み取り・鍵の置き場・操作の主体の共通部分
    Presenter/<コンテキスト>/<ユースケース>.hs   -- レスポンス DTO・読み取りモデル → 表示用の値
    Presenter/{Notice,Failure,Activity,Table}.hs -- 知らせ・失敗・活動・表の共通部分
    View/<コンテキスト>/<画面>.hs                -- 表示用の値 → Brick の部品
    View/{Name,Theme,Notice,Form,Header}.hs     -- 部品の共通部分
    Catalog/<コンテキスト>/<機能>.hs             -- messages/ から生成した文言の関数（11.7.2）
    Cli.hs  Cli/*.hs                            -- 起動の引数の構文。コマンドごとに、操作の型と読み方を一組で持つ（共通の読み方は Cli/Args、記録の操作は Cli/Operation/*）
    Tui.hs  Forms.hs  Preferences.hs            -- 画面のアプリケーション（出来事を画面ごとのキー操作へ振り分ける）、入力画面の一覧、端末ごとの利用者設定
    Tui/{State,Screen,Draw,Transit,...}.hs      -- 画面の状態・見せる内容・描画・待つ操作と、画面ごとのキー操作
  Application/
    Command/<コンテキスト>/<ユースケース>.hs   -- ユースケースごとに 1 モジュール
    Command/{Env,Error,Run}.hs                 -- 共通部分
    Port/<コンテキスト>/<ユースケース>.hs      -- リクエスト DTO・レスポンス DTO
    Port/Resolve/{Error,Value,Reference,Input}.hs
  Query/                          -- 読み取りモデル（*View・*Explanation）。検索・集計もここ
    Traceability/  TracePart/     -- 関係の射影と探索（6.13）、イベントが変える部分の宣言（12.4）
    Explanation/                  -- 残高・判断・記録の説明（6.14）
    FinancialView/  ManagementView/  MasterView/ ほか  -- 画面と CLI が問う単位の読み取りモデル
    Export/  Compliance/          -- 書き出し（10.4）、税務調査向けの出力（6.20）
    Forecast/  AdvancedForecast/  -- 予測の計算（6.24）
  Domain/
    Shared/                       -- Money Id IdResolution Actor Reason Ref Check Validation DateRange Month Text Digest Reads
    Book/                         -- 帳簿の集約（設定・状態・Tx の再生・コマンド・各集約への文脈）と勘定科目（Book/Account）
    Book/{Admission,Revocation,Authorization,AuthoredTx}.hs    -- 受け取った Tx の受け入れ・失効の境界・承認の要る操作（9.11.6・6.22・6.25）
    Book/{TxHistory,Transaction}.hs  Book/Merge/               -- Tx の全体の再生、分岐の競合・統合・解決（9.3.3・9.11.7）
    Book/{TransactionService,PostingBatch,DecisionReview,EntryEvidence,ObservationMatch,RedactionScope}.hs  Book/Readiness/
                                                               -- 集約をまたぐ判断（取引の一括記録・一括の確定・見直しが必要な判断・
                                                               -- 仕訳の証憑・明細との対応・抹消する値の利用範囲・締めの準備）
    Ledger/  Clearing/  Period/   -- 仕訳と転記（JournalEntry は集約）・消込と未消込残高・会計年度
    Fact/  Policy/  Decision/  Assessment/  Correction.hs      -- 経済的事実・方針・会計判断・評価判断・訂正
    Ingestion/  Reconciliation/  Closing/  Reporting/          -- 取込・照合・締め・確定報告
    Asset/  Contract/  Deadline/  Management/  Master/         -- 固定資産・契約と返済予定（Contract/Schedule）・期限・管理会計・マスタ
    Taxpayer/  LegalRule/  Tax/  TaxReturn.hs                  -- 納税者の属性・法令の規則・税務（6.16・6.18・6.19）
    Evidence/  Preservation/  Storage/  Redaction.hs           -- 証憑・法定保存・保存先・値の抹消（6.20・6.21・9.15）
    Membership/  Actor/  AgentActor.hs                         -- 端末の構成と招待（Pairing）・利用者とパスキー・代行者（6.22・6.25）
    Event.hs                      -- DomainEvent（各コンテキストのイベントの和）
  Infrastructure/
    OpenBook.hs  OpenBook/        -- IO の外殻：帳簿の読込・時計と識別子の供給・確定した Tx の追記・サインイン（10.3）
    Store/                        -- 保存データへのアクセス（DAO に相当）。Tx・Manifest・Object・AttestationCache・RecordCopy・SearchIndex・Identity ほか、
                                  --   保存するものごとに 1 モジュール。Layout はフォルダの配置・ロック・原子的な書込（9.1〜9.6・9.13）
    Codec/                        -- 正規化 JSON の符号化・復号（9.2.3, 9.7）
    Crypto/                       -- AEAD・署名・Envelope・復旧・KeyStore（OS の資格情報ストア）（9.8）
    Passkey/                      -- hasskey による本人確認の IO（QR・BLE・規格の中継サービス）（6.25.10）
    Ipc/  Engine/                 -- hushway・shittaka との IPC、起動と監督（9.9）
    Sync/                         -- owl serve の本体（Serve）・起動と停止（Control）・相手への返答（Handler）・原本の取得（Fetch）・
                                  --   Quarantine と昇格・統合の実行（Store）（9.9.1・9.11）
    Storage/  Originals/          -- Storage Provider のアダプタと、原本の取込・検証・書き出し（9.12）
    Membership/                   -- 招待・参加・鍵の受け渡しの IO（6.22）
    Backup/                       -- バックアップと復元（9.14）
    RuleData/                     -- 同梱の法令の規則のデータ（rules/jp/*.toml）の読込（6.19.1）
test/                             -- src と同じ配置に <モジュール>Spec.hs を置く。Support/ は共通の材料
crates/                           -- Rust の Cargo workspace
  hushway/                        -- Peer 同士の QUIC の専用通信路：Full Mesh・Gossip・Anti-Entropy・転送・mDNS
  shittaka/                       -- 探索・類似検索（Qdrant Edge）：候補 ID・スコア・鮮度だけを返す（要件 8.31）
```

この図は区分だけを示し、モジュールをすべては挙げない。大きいモジュール `X.hs` は、役割ごとの `X/*.hs` に分け、`X.hs` は入口（振り分けか再輸出）として残す。1 ファイルは 200〜300 行を目安とし、500 行を超えたら分け方を見直す（検査はしない。振り分けの表・符号化の表・ひとまとまりの手続きは、分けると読みにくくなるなら残してよい）。

業務の判断（規則・計算・既定値・期限・貸借の扱い）はドメイン層に置き、同じ規則を外側の層に書かない。外側の層で必要になったら、ドメイン層の関数か、それを使う読み取りモデルを呼ぶ。

大きい集約は、エンティティ・値オブジェクト・ドメインサービスごとのモジュールに分け、集約と同じ名前のフォルダに置く。コマンドを受ける入口は集約の名前のモジュール（例：`Domain.Management`）だけで、中のモジュールは集約の外から import しない（検証せずに状態を反映する関数が中にあるため。`test/LayerSpec.hs` で検査する）。

命名上の注意：経済的事実（Business Event）と、永続化の単位であるドメインイベント（DomainEvent）を混同しないため、経済的事実のコンテキストを `Fact`、型を `BusinessEvent` と呼ぶ。

## 3.5. 依存ライブラリ

NFR-MNT-006 に従い、以下に限定する。Haskell 側はネットワーク通信を行うライブラリを含めない（P1 の S3 互換の保存先を除く。NFR-SEC-001：利用者が登録した保存先以外へ送信しない）。

**Haskell**

| ライブラリ | 用途 | 使用層 |
| --- | --- | --- |
| base, array, containers, text, time, bytestring | 基本型 | 全層 |
| uuid-types | UUID の表現と解析 | 全層 |
| aeson | 正規化 JSON の符号化（9.2.3） | Infrastructure |
| steady（`packages/steady`）, crypton, ram | ハッシュ・AEAD・Ed25519・X25519・HKDF・Argon2（9.8.1）、消去できる鍵の領域（`ScrubbedBytes`）。crypton の純粋な計算と、UTF-8 の復号は steady だけが呼ぶ | Infrastructure。ハッシュと公開鍵の検査だけは Domain も使う |
| eyrie（`packages/eyrie`） | 系譜型データベース。保存の載せ替えの途中で、今は文書の型だけを使う（`packages/eyrie/docs/design/08-owl.md`） | Infrastructure |
| hasskey | パスキー（WebAuthn）による利用者の確認 | Infrastructure |
| entropy | UUIDv7 の乱数部・nonce | Infrastructure |
| directory, filepath, process | ファイル操作、プロセス（hushway・shittaka の起動） | Infrastructure |
| unix・network（POSIX）／Win32（Windows） | ディスクへの同期、IPC（Unix Domain Socket／Named Pipe）と接続元の確認、OS の資格情報ストア、S3 互換の保存先への HTTP（POSIX だけ） | Infrastructure |
| toml-parser | TOML の読込（DEC-004）・法令の規則のデータ | Infrastructure |
| cassava | CSV の字句解析 | Infrastructure |
| qrcode-core | 復旧用の情報の QR コード | Infrastructure |
| mtl | `ExceptT` | Application, Infrastructure, Interface |
| brick, vty, text-zipper | TUI | Interface |
| haraglide | 画面の文言の型付きメッセージ関数の生成（DEC-040、11.7.2） | Interface |
| hspec, QuickCheck | テスト | test |
| tasty-bench | 実行時間と割り当て量の計測（13 章） | bench |

**Rust**（`crates/`。ツールチェーンは `rust-toolchain.toml` で 1.100.1、依存は `Cargo.lock` で固定）

| クレート | 用途 |
| --- | --- |
| quiche（**0.29.3 以上**。0.29.2 以下は CVE-2026-11941・12707・12523 により不可。現在は 0.30.1） | Raw QUIC |
| boring（quiche が使う版と同じ） | 使い捨ての証明書の作成と TLS Exporter の取出し（公開 API だけ） |
| zeroize | Exporter の値をメモリから消す |
| prost | IPC の Protocol Buffers |
| mDNS のクレート（Phase 7 で選定） | Peer の発見 |
| tokio | 非同期 I/O。quiche は hushway が 1 つの UDP ソケットの上で直接駆動し、受け取ったデータグラムを宛先の接続 ID で振り分ける。tokio-quiche は使わない（依存が 300 を超え、保守の終わったクレートを含むため。供給網を小さく保つ） |
| proptest | テスト（性質テスト） |
| qdrant-edge 0.9.0（固定。推移的依存の勧告は期限付きで受容：要件 8.31.7、`ci/cargo_audit.py`）・hmac・sha2・getrandom | 探索・類似検索（shittaka の内部に閉じる） |

- 静的検査を厳しく強制する：`unsafe_code` は `forbid`。clippy の `all`・`pedantic`・`nursery`・`cargo` を `deny` とし、本体では `unwrap`・`expect`・`panic`・添字・`as` の変換・標準出力への出力を禁止する（テストでは許す）。`cargo fmt --check` と `cargo clippy --all-targets -- -D warnings` が通らなければ CI を止める。
- 速度：release は `lto = "fat"`・`codegen-units = 1`・`opt-level = 3`。速さのために安全性の検査・`unsafe` を足さない。
- quiche の下限を `Cargo.toml` と CI で検査し、CI で `cargo audit` を実行する。既知の脆弱性があればリリースを止める。例外にする場合は責任者・理由・期限・代替策を記録する（NFR-SEC-015）。
- 外部ツールに依存しない（DEC-024）。

## 3.6. エラー処理

業務上の失敗とプログラム自体の異常を同じ型に入れない。失敗を三つに分類し、層ごとに表現を固定する。

| 分類 | 例 | 表現 | 発生する層 | 処理方針 |
| --- | --- | --- | --- | --- |
| `DomainError` | 貸借不一致、締め済み期間への転記、過剰消込、保存義務の残る所在の削除、法令の規則の欠落による判定不能 | ADT ＋ `Either`／複数の違反は `Validation` で集める | Domain | 利用者に原因と修正方法を示す（5.7） |
| `InfrastructureError` | ロック、読書き、容量不足、形式の版、復号・署名の失敗、鍵の保管、保存先、IPC、ネットワーク | ADT（Infrastructure で例外から変換） | Infrastructure | 帳簿を変更せず中断し、復旧方法を示す。ネットワーク・Rust のプロセス・保存先の停止で記帳を止めない |
| 実行時例外 | 実装の誤り、内部で不変条件が破れた | `Control.Exception`（`SomeException`） | どこでも | 最上位でだけ捕捉し、安全に異常終了する |

```haskell
data InfrastructureError
  = StoreError StoreError           -- Locked, Stale, Diverged, ReadFailed, WriteFailed, StorageFull, UnsupportedFormat
  | CryptoError CryptoError         -- KeyStoreUnavailable, KeyNotFound, DecryptFailed, SignatureInvalid, UnknownAlgorithm
  | StorageProviderError StorageId StorageError   -- 9.12.1
  | IpcError IpcError               -- EngineNotRunning, ConnectionRejected, ProtocolVersion, MessageTooLarge
  | NetworkError NetworkError       -- PeerUnreachable, AuthenticationFailed, TransferAborted
  | PasskeyError PasskeyError       -- 本人確認の失敗（hasskey の HasskeyError：QR・近接性・中継・認証器・検証）（6.25.10）
```

規則：

1. **ドメイン層は `throw` / `error` / `undefined` / 部分関数を使わない。** 業務上の失敗は必ず `Left` で返す。
2. **一度に全部を示す検証には `Validation` を使う**（UX-012, FR-CLS-002）。
3. **Infrastructure は IO 例外を外に漏らさない。** 同期例外だけを捕まえて `InfrastructureError` に変換し、操作対象（パス・保存先の ID・端末の ID）を構成子に持たせる。秘密・平文の会計データを持たせない。
4. **Application は `ExceptT AppError IO` で書く。** 書込は `bracket` でロックの解放を保証する。
5. **実行時例外は最上位（`Interface`）でだけ捕まえる。** 終了コード 70 で「内部エラー（不具合）」とし、例外の要約と再現情報（コマンド、OWL の版）を表示する。会計データの内容・秘密は表示しない（NFR-SEC-007, NFR-SEC-013）。
6. **非同期例外は握り潰さない。** `bracket` によるロック解放と一時ファイルの破棄だけを行い、再送出する。
7. **セキュリティ上の失敗を弱い方式で回避しない。** 復号・署名の検証・鍵の保管に失敗したら、平文の保存や検証の省略に切り替えず、失敗として示す（NFR-SEC-016）。
8. **表示は Interface 層だけが行う**（11.5）。

| 分類 | 終了コード（11.6） |
| --- | --- |
| `DomainError` | 1 |
| `InfrastructureError` | 4 |
| 実行時例外 | 70 |
