# OWL 課題管理表

基本設計書（[第 14 章 実装順序](../design/14-implementation-order.md)）の Phase ごとに、何が終わり何が残っているかをまとめる。設計書の各章と実装（`src/`・`crates/`・`test/`）を照らし合わせて判定する。

- 1 課題は 1 行だけに置き、所属 Phase は課題 ID の数字で決まる。他の Phase の作業はその課題の行に書かず、関連する課題 ID を「関連・備考」に書く。
- 状態は **完了**（設計どおりに実装し、テストがある）・**一部**（一部だけ実装、未検証を含む、または設計と違う形で仮に実装）・**未着手** のいずれかだけを使う。
- 「完了範囲」と「残り・未検証」を分ける。状態が完了なら「残り・未検証」は「—」、未着手なら「完了範囲」は「—」とする。
- 優先度は要件定義書の P0〜P3。Phase の番号と優先度は別物で、P0 は Phase 10 までと、Phase 28（保存の載せ替えと初期リリースの約束）で完成させる。
- 確認（Windows、GHC 9.14.1）：`just lint`、`just test` が通る。Linux・macOS は CI で確かめる。テストの件数はここに書かない（書くとすぐ古くなる。CI の結果を正とする）。
- 「全体の状況」の課題数と状態は各 Phase の行から数える。食い違いと、残りがあるのに完了とした行は `just lint`（`ci/tracker.py`）が検出する。

## 全体の状況

| Phase | 優先度 | 内容 | 状態 | 課題数（完了/一部/未着手） |
| --- | --- | --- | --- | --- |
| 0 | — | 会計の中核 | 一部 | 13（12/1/0） |
| 1 | — | 文書の整備 | 完了 | 1（1/0/0） |
| 2 | P0 | 会計上の変更の管理 | 完了 | 6（6/0/0） |
| 3 | P0 | 証憑と法定保存のドメイン | 完了 | 10（10/0/0） |
| 4 | P0 | Storage Provider・検索・税務調査向けの出力 | 完了 | 5（5/0/0） |
| 5 | P0 | Canonical Store・バックアップと復元 | 完了 | 9（9/0/0） |
| 6 | P0 | 暗号・鍵・データ移行 | 完了 | 3（3/0/0） |
| 7 | P0 | Rust の workspace・IPC・プロセスの監督・justfile・CI | 完了 | 9（9/0/0） |
| 8 | P0 | Peer の認証・ペアリング・Membership | 完了 | 5（5/0/0） |
| 9 | P0 | 2 台の同期 | 一部 | 16（14/2/0） |
| 10 | P0 | CLI・受入・性能・公開ドキュメント | 完了 | 25（25/0/0） |
| 11 | P1 | 仕訳辞書 | 完了 | 1（1/0/0） |
| 12 | P1 | 税務調査向けの出力・hledger 形式の出力・専門家に見せる資料 | 一部 | 3（2/1/0） |
| 13 | P1 | Full Mesh・Discovery Lease・Actor/承認 | 一部 | 4（3/1/0） |
| 14 | P1 | スキャナ保存・インボイス・仕入税額控除・判断規則・特定電磁的記録 | 一部 | 5（0/5/0） |
| 15 | P1 | 管理会計 | 完了 | 6（6/0/0） |
| 16 | P1 | 探索エンジン・NAS/S3 Storage Provider | 一部 | 2（0/2/0） |
| 17 | P2 | 予算・費用配賦・資金繰り予測の高度なモデル | 一部 | 3（0/3/0） |
| 18 | P1 | 契約台帳・期限エンジン | 一部 | 2（1/1/0） |
| 19 | P1 | 制作資産・補助金・法人化/承継・関係当事者・源泉徴収/申告・主体/承継アクセス | 一部 | 8（0/4/4） |
| 20 | P2 | ロイヤリティの変動対価・決算期変更/廃業/清算・継続企業の評価記録 | 一部 | 3（0/3/0） |
| 21 | P1 | 探索・類似検索 shittaka | 一部 | 6（3/2/1） |
| 22 | P2 | 制作台帳（リソース管理） | 一部 | 4（1/0/3） |
| 23 | P1 | 複数会計基準対応（日本基準・IFRS 等の出し分け） | 一部 | 10（1/0/9） |
| 24 | — | データ保存・暗号・永続化の設計課題（9.17） | 完了 | 7（7/0/0） |
| 25 | P1 | 契約条件の予定表（貸付・借入の返済、前払・前受） | 一部 | 7（3/3/1） |
| 26 | P1 | 活動のフィード（誰が何をしたか） | 一部 | 5（1/0/4） |
| 27 | P2 | 表と系譜の閲覧（visual） | 一部 | 5（1/0/4） |
| 28 | P0 | 保存の eyrie への載せ替えと初期リリースの約束 | 一部 | 13（8/5/0） |

## Phase 0：会計の中核（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T0-01 | 共有カーネル（Money・Positive・Id・Reason・Validation・ContentHash・短縮 ID の解決） | 完了 | `Domain/Shared/*` | — | — |
| T0-02 | Book・Account・標準勘定科目・帳簿の準備状況 | 完了 | `Domain/Book*` | — | — |
| T0-03 | Period（会計年度・会計期間） | 完了 | `Domain/Period/FiscalYear` | — | — |
| T0-04 | Evidence（登録・紐付け・差替・取下げ・Waiver） | 完了 | `Domain/Evidence` | — | — |
| T0-05 | Ingestion & Matching | 完了 | `Domain/Ingestion` | — | — |
| T0-06 | Fact・Policy・Decision | 完了 | `Domain/{Fact,Policy,Decision}` | — | 利用者定義の判断規則・自動提案は P1（T14-04） |
| T0-07 | Ledger（下書き・転記・取消・PostingService） | 完了 | `Domain/Ledger/*` | — | — |
| T0-08 | Clearing・Reconciliation・Closing・Reporting | 完了 | `Domain/{Clearing,Reconciliation,Closing,Reporting}` | — | — |
| T0-09 | Asset（登録・評価・定額法の償却額の計算と償却仕訳の生成・見積りの改訂・売却と除却） | 完了 | `Domain/Asset` | — | — |
| T0-10 | 読み取りモデル `OpenItemView`・`JournalView` | 一部 | `Query/*`（計算とテスト） | どちらも製品から呼ばれていない。画面と CLI は `Query.FinancialView` を使うので、統合するか削除し、設計書（4.4・6.9.5・11.7）を合わせる | 説明系は T10-04 |
| T0-11 | 平文の JSON Tx の保存・`linearize`・`mergeBranches` | 完了 | `Infrastructure/Store/Tx`・`Domain/Book/Merge` | — | Canonical Store に置き換えた（T5-01〜T5-05） |
| T0-12 | アプリケーション層のユースケース（87） | 完了 | `Application/Command/*`・`Port/*` | — | — |
| T0-13 | 業務の判断のドメイン層への集約と、大きいモジュールの分割（全 Phase のソースの整理） | 完了 | **外側の層からドメイン層へ移した規則**：記録と承認の権限・主体の決め方、端末の招待と鍵の配布、受け取った Tx の受け入れ、分岐の統合、原本の状態の判定、まとめて下書き・確定できるものの選択、取引の一括記録、仕訳の訂正の範囲、返済の進み具合、月と年度と一年以内の境の計算、機能通貨、税区分の代表、パスキーと招待の期限、空白の判定など。**分けた範囲**：`Domain` の集約（仕訳・証憑・契約・取込・税務・法定保存・管理会計・資産・方針・事実・判断・評価・締め・報告・照合・期限・Membership・Actor・帳簿の状態）を、エンティティ・値オブジェクト・ドメインサービスへ。`Query`（追跡・説明・財務・管理会計・予測・書き出し）、`Application`（参照の解決・共有の入力）、`Infrastructure`（Tx・Manifest・Envelope・復旧・同期・バックアップ・原本・S3・IPC・サインイン）、`Interface`（CLI・画面・一覧・文言）、hushway（`node`・`ipc`・`sync`）、テストとベンチも同じ単位へ。集約の中のモジュールを外から使えないことは `LayerSpec` で検査する。**一緒に直した不具合**：Quarantine の理由 4 種が読み直すと検証待ちに変わる、画像の原本を種類不明として記録する、科目マスタと財務の画面が先の日付の仕訳や別の年度を集計する、見出し科目の残高の説明が子の科目を含まない、訂正した仕訳の取崩しの予定が残る、配賦する額と補助科目の残高の数え方の食い違い、取消した仕訳が資金繰りの予測に残る、曖昧な補助科目を受け付ける、重複した判断規則の名前を示さない、財務諸表の導いた行が英語の画面でも日本語になる、取引先ごとの回収の予測が慣らしの結果を捨てて初期値から標本を集める、など。**確かめたこと**：各コミットで全テストと lint、2 台と 10 台の結合テスト、整理前との全ベンチの比較（資金繰りの予測の割り当ては 17% 減、取引先ごとの回収の予測は 73% 減。管理会計の画面・財務諸表の表・帳簿の状態は、示す内容か数え方が変わった分だけ増えた） | — | 配置は設計書 3.4。1 ファイル 200〜300 行を目安にし、検査はしない。500 行を超えて残したのは、保存形式の対応表（`Codec/Stored`）と `ipc.proto` の写し（`ipc/wire`）、hushway の結合テスト。文言の一致で失敗の理由を分ける箇所が `Store/Layout/Failure` に残る（`docs/known-issues.md`） |

## Phase 1：文書の整備（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T1-01 | 文書の整備（要件定義書・基本設計書・CLAUDE.md） | 完了 | 要件定義書・基本設計書・CLAUDE.md の整備（実装に合わせた更新は各課題で行う） | — | 利用者のレビューは不要とした |

## Phase 2：会計上の変更の管理（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T2-01 | 仕訳の訂正方式（取消・訂正・差額修正）と消込を含む取消（J10） | 完了 | `Domain/Correction`・`Decision` | — | — |
| T2-02 | 変更区分（C1〜C6） | 完了 | `Domain/Shared/Change`・`Decision` | — | — |
| T2-03 | 評価判断（誤謬・重要性） | 完了 | `Domain/Assessment` | — | — |
| T2-04 | 報告版の確定・承認・交付 | 完了 | `Domain/Reporting` | — | — |
| T2-05 | `KnownOn` と記録時点・認識時点の区別 | 完了 | `Query/History`・`CorrectionView`・`SubsequentEventView`・`owl journal show`（当期訂正と再開訂正。訂正を記録した時点の締めの状態で決める）・`owl report subsequent` | — | — |
| T2-06 | 修正した報告版（修正再表示・遡及適用・組替え）と期間別影響額（RS1〜RS3） | 完了 | `Domain/Decision`・`Domain/Reporting/Amendment`・`Command/Reporting/AmendReport`・`Query/ReportLineageView`・`owl report lineage` | — | 画面（TUI）は T10 で |

## Phase 3：証憑と法定保存のドメイン（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T3-01 | Evidence の拡張（6.3）：原本（子エンティティ・Artifact ID・取得経路・取得日時・取得者・取得元）、書類の種類（FR-EVD-001 の全種）、記載事項の抽出値と確認値（確認の履歴）、Waiver の理由（未入手・紛失） | 完了 | `Domain/Evidence`・`Application/Command/Evidence/ConfirmDocumentFields` | — | 異なるアルゴリズムのハッシュの比較の禁止（E8）は T5-01、複数の所在（AC-074）は T3-05 |
| T3-02 | Taxpayer：課税期間ごとの属性（申告の種類・青色申告・課税状態・インボイスの登録・会計期間・課税期間・規則の版）と `ConsumptionTaxMethod` の履歴（6.18） | 完了 | `Domain/Taxpayer`・`Taxpayer/{Profile,Method}` | — | 計算方式の適用可否は規則のデータで評価（2割・3割特例の境界は規則から読む）。AC-075・TP1〜TP5 |
| T3-03 | LegalRule（6.19）：規則の型（対象・施行日と適用期間・前提・値・例外・評価の版・出典・確認状態）、規則の検査、規則の組、評価の日による版の選択（`RuleGap`）、帳簿への採用の記録（`RuleSetAdopted`）、判定の根拠の表示（FR-RUL-006。専門家の確認を待つ状態は持たない）、法令上の例外の Waiver、同梱の規則のデータ（`rules/jp` の 50 規則、組の版 `jp-2026.18`。一次資料で確認、3割特例は平成28年改正法附則第51条の3、期限規則10件は6.27.5、法人の関連者間取引の特定事項記載書類は法人税法施行規則第59条の2・第67条の2と令和8年財務省令第18号附則第8条で 2026-04-01 以後に開始する事業年度から 7 年（欠損金の年度は 10 年）、6.20.5）とその読込 | 完了 | `Domain/LegalRule`・`Domain/LegalRule/Ref`・`Application/Command/LegalRule/AdoptRuleSet`・`Interface/Presenter/LegalRule/Review`・`Infrastructure/RuleData`・`rules/jp`・`Domain/Preservation/Retention`（`RelatedPartySpecifiedMatters`） | — | — |
| T3-04 | Preservation：保存区分・保存義務・保存措置・運用の申告・評価（`NeedsReview`）・保存期間の計算・電子取引データの検索要件の免除と猶予の評価・削除を止める理由（6.20） | 完了 | `Domain/Preservation`・`Preservation/{Classification,Retention,Obligation,Measure,Practice,Compliance}` | — | 税務調査向けの出力（`RecordInspectionExport`）は T4。P-22・P-23・P-24 と法令の境界値のテストあり |
| T3-05 | Storage：保存先・所在・検証・可用性の観測・所在の削除（6.21） | 完了 | `Domain/Storage`・`Storage/{Provider,Location}` | — | ST1〜ST6・AC-072・AC-074。実際の読み書きは T4 |
| T3-06 | Tax の P0 部分：TaxAssessment 集約（6.16.1・6.16.4） | 完了 | `Domain/Tax`・`Command/Tax/{AssessTax,ReassessTax}`・`Query/TaxAssessmentView`・`owl tax` | — | 判定は規則の根拠か `RuleGap` を持ち、前提を満たすと答えていなければ要確認。再評価は置き換えの記録。画面（TUI）はない。登録状況・仕入税額控除は P1（T14-02・T14-03） |
| T3-07 | 例外的な削除（redaction、9.15・DEC-022・DEC-031）のドメイン：原本の削除と保存義務の評価 | 完了 | `Domain/Redaction`・`Evidence` の `Redacted`・`owl redact --original`（`Infrastructure/Originals`） | — | 値の抹消は T5-09 |
| T3-08 | 拠点（Office、6.23.1）：帳簿作成時の初回拠点、主たる拠点の切替・閉鎖（MS1・MS2）、CHK-MST-01 | 完了 | `Domain/Master/Office`・`Application/Command/Master/{RegisterOffice,ChangeOffice,SetPrimaryOffice,CloseOffice}`・帳簿作成画面の拠点の入力欄 | — | `owl master office` は T10-06・T10-16 |
| T3-09 | 補助科目（6.1.3・6.23.3）：Account 集約の子エンティティ、指定必須、明細の補助科目の検証（MS5・J13）、`SubaccountBalanceView`（MS6） | 完了 | `Domain/Book/Account`・`Domain/Ledger/PostingService`・`Application/Command/Chart/{Add,Change,Deactivate,Reactivate}Subaccount`・`SetSubaccountRequirement`・`Query/SubaccountBalanceView`・`Domain/Book/Readiness`（CHK-MST-03） | — | — |
| T3-10 | 取引先（Counterparty、6.23.2）：登録・変更・無効化、登録番号の形式（MS7）、Fact・JournalLine・Evidence の取引先を自由文字列から `CounterpartyId` へ | 完了 | `Domain/Master/Counterparty`（Office とともに `Domain/Master/` へ移動）・`Domain/{Fact,Evidence,Ledger/PostingService}`（参照の検証）・`Domain/Book/Readiness`（CHK-MST-02）・`Application/Command/Master/{Register,Change,Deactivate,Reactivate}Counterparty`・`Query/MasterView.counterpartyView` と TUI マスタ画面（T10-16） | — | — |

## Phase 4：Storage Provider・検索・税務調査向けの出力（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T4-01 | ローカルの Storage Provider（9.12） | 完了 | `Infrastructure.Storage.Local`、`owl storage add`（`local`・`external`）と `owl storage list`。保存先の識別、操作の可否、未対応時の拒否（ST2） | — | NAS・S3 は P1 |
| T4-02 | 原本の取込と検証 | 完了 | `owl evidence add --electronic`・`storage verify`。原本のディスクへの同期・再読込、暗号化した所在、存在・読取・ハッシュと観測日時。未参照原本の検出と再利用（CHK-STG-03） | — | [操作例と原本の扱い](../design/09-persistence/12-storage-provider.md#9124-ローカルでの操作例)。統合テストは `test/Infrastructure/OriginalsSpec.hs` |
| T4-03 | 証憑の検索の速さ（9.13.2） | 完了 | 開いた帳簿の状態を全件調べる（`Query.EvidenceSearch.searchEvidence`）。証憑 10,000 件で 0.004 秒以内。以前の暗号化した SQLite の索引と `owl cache rebuild` は、測って遅いと分かったのでやめた（12.4） | — | — |
| T4-04 | 電子取引データの検索 | 完了 | `Query.EvidenceSearch`・`owl evidence search`。確認済みの取引年月日・金額の範囲と取引先の複合条件、運用の申告・記録済みの評価と根拠の表示（AC-078） | — | — |
| T4-05 | 最小限の税務調査向けの出力 | 完了 | `Query.Compliance.InspectionExport`・`owl compliance export`。期間指定、出力前確認、原本・CSV・書面用一覧、再読込照合、失敗理由、`InspectionExported` と照合成功時の保存措置（AC-079） | — | 完全な出力は P1 |

## Phase 5：Canonical Store・バックアップと復元（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T5-01 | Envelope と保存オブジェクト・用途とアルゴリズム ID を持つハッシュの型（9.2） | 完了 | `Domain/Shared/Digest`（`Digest p`・`sha256/<用途>/1`）・`Store.Object` | — | — |
| T5-02 | Tx DAG（親 Tx の集合、9.3） | 完了 | `Codec`（Tx 本体の形式 2：親を Tx ID と `TxDigest` で参照）・`Store.Tx` | — | — |
| T5-03 | Manifest（9.4） | 完了 | `Store.Manifest`（端末ごと・seq・前の Manifest のハッシュ・末端・Tx の数）・巻き戻しの検出・`Engine.watchBook` の告知 | — | — |
| T5-04 | 原子的な書込（ロック・fsync・rename、9.5） | 完了 | `Store.Layout`（`withLock`・`writeDurably`）・`owl unlock`・9.5.3 の障害の注入 | — | — |
| T5-05 | 読込・検証・再生（9.6） | 完了 | `Store.Tx.loadBook`（照合の失敗は照会のみ・Equivocation の拒否）・検証の証明のキャッシュ（9.13.1、`Store.AttestationCache`：端末の鍵で暗号化。状態は毎回再生し、`owl check` は証明を使わず全件を検証）・右下の確認の表示 | — | — |
| T5-06 | 形式の版（9.7） | 完了 | `owl.toml` の `book.format`・Envelope・Tx 本体・Manifest・目録の版 | — | — |
| T5-07 | バックアップと復元（9.14） | 完了 | `Infrastructure/Backup`・`owl backup`・`owl backup verify`・`owl restore` | — | 目録のハッシュと末端は署名・暗号化した要約で照合する。差分・遠隔・世代管理・自動のバックアップは候補（未定） |
| T5-08 | 規模 S の性能を満たす読込と追記（12.4 の方式） | 完了 | 開くとき：オブジェクトのファイルを並行して読み（`Store.Layout.readAllStrict`）、検証の証明がある Tx はファイルのハッシュの一致で署名の検証を省き復号だけ（`Store.Object.decodeKnownObject`、9.13.1）・読込の間の鍵の記憶（`rememberingKeyStore`）・Envelope の一度だけの復号（`openObject`）。追記はセッションが知っている正本と一致すれば読み直さない。報告書の小計は自分の明細の寄与だけを持つ（`allContributions`、6.12）。`owl trace` は関係を同一性の順に一度だけ突き合わせる。`owl` は RTS の `-F3`。`just scale 10000`（基準機の Windows）で status・trace・report finalize・check が Windows の目標（12.4）以内 | — | P0（NFR-PRF-006）。`owl check` は全件を検証する。追記 1 件は件数に比例（10,000 件で 0.3 秒。Object ID の分け方が効いていない）・最大メモリ 4GB（L の目標 1GB を超える）は 12.4 に記録し、規模 L の測定（T10-12）で見直す |
| T5-09 | 自由記述の値の抹消（`ValuesRedacted`・`RedactionHash`、9.15.3。DEC-031） | 完了 | 署名の対象はソルト付きのハッシュだけを持ち、値は同じ保存オブジェクトの署名の外に置く（`Codec.Redactable`）。帳簿の記載事項は保存期間が過ぎたと計算できる場合だけ抹消（`Preservation.booksRetention`・`Domain/Redaction`）・宣言の後にファイルから消し、派生データも捨て、中断しても次に開いたときに続ける・同期した端末でも消す（`AwaitingRedaction`）・宣言のない欠落の検出（CHK-INT-04）・`owl redact <ID>`・`owl redact <TX> --value`・イベントの文字列の欄の分類に漏れがないことの検査 | — | 原本の削除は T3-07・T10-06 |

## Phase 6：暗号・鍵・データ移行（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T6-01 | 正規化 JSON・Ed25519 の署名・XChaCha20-Poly1305 の暗号化（9.8） | 完了 | `Infrastructure.Crypto`（crypton）・`Crypto.Envelope`（RFC 8785 正規化・アルゴリズム ID・AAD に見出し）・Tx/Manifest/バックアップ要約の封印と読込時の検証。改ざん・鍵違い・差替えは拒否（P-20 テスト） | — | — |
| T6-02 | 鍵の保管・包装・更新・復旧コード | 完了 | `Crypto.KeyStore`（OS 資格情報ストア、fail-closed）・鍵包装（X25519+HKDF、往復テスト）・`owl init` の復旧コード表示と確認・復旧パッケージ（全 DEK/EEK 版、Argon2id）・`owl peer recover`・`owl peer rotate-keys`（新版で以後のオブジェクトを暗号化、古い版は保持、分岐中は拒否） | — | — |
| T6-03 | データ移行（9.16、`owl migrate`） | 完了 | `Store.Migration`（`--dry-run`、移行前後の状態・件数・完全性の照合、一致したときだけ切替、移行元は `.migrated-v1/` に保全） | — | 旧形式の原本（`evidence/sha256/`）の移行は対象外。該当時は変更せず中止する |

## Phase 7：Rust の workspace・IPC・プロセスの監督・justfile・CI（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T7-01 | Cargo workspace・`rust-toolchain.toml`・`Cargo.lock`・lint の設定 | 完了 | `crates/` | — | — |
| T7-02 | quiche の下限（0.29.3 以上）の検査 | 完了 | `crates/hushway/tests/supply_chain.rs`（CI で実行） | — | — |
| T7-03 | IPC（Protocol Buffers・版付き・16 MiB の上限・共通の検証例） | 完了 | `Ipc/{Wire,Message}`・`hushway::ipc`・`proto/owl/ipc/v1` | — | — |
| T7-04 | IPC の口：Windows の名前付きパイプ（所有者だけの ACL・最初のインスタンス・リモートの拒否・PID・トークンの定数時間の比較・1 接続） | 完了 | `Ipc/Pipe` | — | — |
| T7-05 | IPC の口：Unix Domain Socket（権限 0700 の使い捨てのフォルダ・先取りの拒否・PID・1 接続） | 完了 | `Ipc/Pipe`（読み書きは Windows と共通）。Linux・macOS の CI で確認 | — | — |
| T7-06 | hushway の起動・監督・再起動の方針・停止の理由の表示（hushway が止まっても記帳が続く） | 完了 | `Infrastructure/Engine`・`app/Main.hs` | — | — |
| T7-07 | CI（quiche の下限・`cargo audit`・Haskell の依存の勧告・要件 ID の一覧・テスト・ベンチ） | 完了 | `.github/workflows/ci.yml`・`.github/actions/setup`・`ci/`・`justfile`。lint、hasskey（Windows・Linux）、owl（Windows・Linux・macOS）が CI で成功 | — | — |
| T7-08 | `owl serve`（同期の間だけ常駐）・`owl sync start / stop / status` | 完了 | `Infrastructure/Sync/{Control,Serve}`・`Query/SyncView`・`Interface/{Controller,Presenter}/Sync/Service` | — | 最終同期日時と、未同期・隔離中の件数は転送（Phase 9）で加える |
| T7-09 | justfile（`build`・`test`・`lint`・`run`・`bench`・`bench-save`・`bench-compare`・`ci`） | 完了 | `justfile`・`bench/` | — | — |

## Phase 8：Peer の認証・ペアリング・Membership（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T8-01 | 阻止条件：quiche の公開 API で TLS Exporter の値を取り出せることの確認 | 完了 | `hushway::exporter`・`tests/exporter.rs`（quiche 0.30.1） | — | — |
| T8-02 | 2 台の QUIC 接続（Raw QUIC・ALPN `owl/1`・connection migration の無効化・使い捨ての TLS 鍵） | 完了 | `hushway::{node,tls}`、`EngineSpec` の 2 台の結合テスト | — | — |
| T8-03 | Peer の認証の手順（ストリーム 0 での証明の交換と判定の中継） | 完了 | `hushway::auth`・`Engine` の `Authenticator`・`Infrastructure.Membership`（署名と検証、Membership に基づく判定。未知の Epoch・失効後・組織や帳簿の不一致は拒否） | — | 相手の Epoch が新しい場合の同期してからの再試行は Phase 9 |
| T8-04 | ペアリング（9.10.3、`owl peer invite/join`） | 完了 | `owl peer invite/join/list/show/role/revoke`・招待コードと HMAC・招待コードの QR 表示（`Infrastructure.QrCode`）・指紋の承認（`[y/N]` の表示と受理を一致、`isApproval`）・`KeyEnvelope` の配布（全 DEK/EEK 版）・認証後のペイロード（hushway は中身を解釈しない）。参加時の構成員の一覧は招待した端末が署名し期限（7 日）を持ち、読込のたびに固定した招待側の公開鍵で検証、帳簿に自分の登録が現れたら削除（`JoinedMembership`）。検証を副作用の前に置く（`stagedKeyStore` に溜めて全検証の後に確定）。参加する端末は招待した端末と同じ種類（IPv4・IPv6）のアドレスで待ち受ける。Docker の 2 台（IPv4・IPv6 だけの LAN の両方）でペアリングから同期まで通る（`just e2e`） 。参加の失敗理由を `.owl/logs/pairing.log` に区別して記録（`Infrastructure.PairingLog`） | — | — |
| T8-05 | Membership と失効・Membership Epoch（6.22） | 完了 | `Domain.Membership`・Epoch の Tx/Manifest への組込み・失効と鍵の更新・復旧（Root 鍵の署名で全端末を失効）・読込時の作成者検証 | — | AC-084。失効後に作られた受信 Tx の拒否は Quarantine（Phase 9） |

## Phase 9：2 台の同期（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T9-01 | Gossip（告知・中継・本人の告知の優先・新しく認証された端末への送信） | 完了 | `hushway::gossip`・`Engine.watchBook` | — | — |
| T9-02 | 再送と送信の待ち行列 | 完了 | `hushway::{retry,outbox}` | — | — |
| T9-03 | Anti-Entropy（Manifest の照合と欠落の補完） | 完了 | `hushway::sync`（範囲ハッシュ・Want）・`Infrastructure.Sync.Store`・IPC 在庫/オブジェクト/Manifest 要求。接続時・5 分周期・告知契機・`SyncNow`。自端末の告知の前に在庫を owl に求め直す（古い在庫で照合に答えない）。Docker の 2 台で双方向の同期と、ネットワークから外した間の記録のつなぎ直し後の補完（AC-088）を確認 | — | — |
| T9-04 | 転送・帯域制御 | 完了 | 同期/原本ストリーム分離、urgency 優先度、トークンバケット（同期 8 MiB/s・原本 1 MiB/s・同時原本 2）、構成員・利用者構成の変更 Tx の優先クラス（owl が IPC で伝え、hushway の送信待ちで先頭側に入れる。鍵の更新は Tx に現れないため対象外）、flush 時のペーシング（quiche の送信時刻を待つ） | — | — |
| T9-05 | Quarantine と検証・正本への昇格 | 一部 | `Infrastructure.Sync.Store`（形式・帳簿・復号・正規化・署名・Membership/Epoch・権限・DAG・帳簿を再生できること、親待ち再検証、`owl sync quarantine [--discard]`）。失効した端末から届いたものは受信の入口で受け取らない（`isCurrentPeer`。Docker の 2 台で失効後の記録が相手の正本に入らないことを確認）。失効の境界（6.22.2、DEC-043、`beyondRevocation`）：失効した端末の失効前の Epoch の Tx は、失効の Tx か有効な端末の Tx の祖先にあるときだけ昇格し、中継されても同じ判定で拒否する。ロックは最大 5 秒待つ（9.5.1。同期中の操作が偶然の重なりで失敗しない） | 会計上の整合性の検証（FR-SYN-005）。分岐していない系列で届いた記録は、再生できれば正本に入る。貸借の合わない仕訳、締めた月への仕訳が入ることを、保留の試験で再現している（`QuarantineSpec`）。いまは分岐を統合するときだけ確かめる。保存の形式を eyrie に置き換えるときに、記録ごとの判断（`Domain.Book.Step`）で断る | 承認検証は T13-04 で実装。AC-087。それまでは同期の後の `owl check` で見つける（`docs/known-issues.md`） |
| T9-06 | 決定論的な統合 Tx・Attestation・Equivocation の拒否 | 完了 | `Domain.Book.Merge`（親 ID 順・UUIDv8・無署名内容の再計算検証）、Attestation オブジェクト、同一 Tx ID 異 digest・同一オブジェクト ID 異内容の証拠保全 | — | AC-085 |
| T9-07 | 競合と解決 Tx（`owl sync conflicts/resolve`） | 完了 | `conflictReport`（試算表の差を含む）・`resolveBranches`（除外 Tx と理由を記録、履歴に残す）・CLI | — | AC-086 |
| T9-08 | 原本の明示的な取得（`owl evidence fetch`） | 完了 | `Infrastructure.Sync.Fetch`・転送鍵（EEK 包装）・ChunkHash・ContentHash 照合・所在/検証の同一 Tx 記録。ハッシュ不一致時は保存せず所在と `EvidenceVerified (Failed HashMismatch)` を記録 | — | AC-089 |
| T9-09 | mDNS による発見 | 完了 | `hushway::mdns`（`_owl._udp`、A/AAAA、ff02::fb と 224.0.0.251、TXT は不透明な組織値のみ、認証まで同期しない）。全アドレスの広告は送信元のアドレスとインターフェース（IPv6 の scope id）で解く。IPv6 のソケットは IPV6_V6ONLY で IPv4 と同じポートに並べて結ぶ。Docker の 2 台で IPv4 の LAN と IPv6 だけの LAN の両方で発見・接続・同期を確認（`two_peers.py --ipv6`） | — | — |
| T9-10 | 三つ以上の系列の競合の判定（MG1・MG2） | 完了 | `Domain.Book.Merge`（`divergedBranches`・`sharedRecords`・`bookWideTxs`）。以前は土台の系列と残りの全体だけを比べ、残りの系列どうしの競合と、一部の系列が共有する Tx の競合を見落として自動で統合していた。まとめた判定が二つずつの判定と一致することを性質テストで確認（`MergeSpec`） | — | 9.11.7。FR-DST-007 |
| T9-11 | 競合の解決と再生の整合（解決した帳簿は残した系列と同じ） | 完了 | `Domain.Book.Transaction.excludedTxs`（除外の計算を一か所にまとめる）・`Domain.Book.Merge.Conflict.contradictedResolutions`。以前は、残す系列の末端の ID が最小でないと解決した後の帳簿が開けず、逆の系列を残した二つの解決を自動で統合して両方の記録を除外していた（`MergeSpec`） | — | 9.11.7。FR-DST-011、AC-086 |
| T9-12 | 16 MiB を超える記録の同期 | 完了 | 確定報告書は寄与明細を保存せず、基準 Tx の時点の台帳から計算し直す（`Domain.Reporting.Breakdown`・`Query.ReportBreakdowns`）。要約を数値用と寄与用に分け、合わなければ寄与を見せない（`Domain.Reporting.Digest`）。上限（16 MiB から包む分の 1 KiB を引いた値）を超える記録は、書く前に断る（E-STO-008）。帳簿に上限を超える記録があれば `owl sync status` に示す。明細 14 万件の帳簿の試算表が 2 台目に届くことを確かめる（`Infrastructure.Sync.LargeReportSpec`） | — | 6.12.5・9.11.5。以前は仕訳 100,000 件の帳簿の報告書が 1 通 30〜32 MB で、それを親に持つ以後の記録も届かなかった。hushway は変えていない |
| T9-13 | 失効の境界と構成員の変更の権限の抜け道 | 完了 | eyrie の採否の試作（`packages/eyrie/docs/requirements.md` の 10.1）との比較で見つけた三つを直した。① 失効した端末が、自分の並行する Tx どうしを統合すると、統合 Tx が別の端末の裏書きと数えられた（`Domain.Book.Revocation`）。② 並行する系列の構成員の変更で大きくなった Epoch を名乗ると、境界の判定を受けなかった（同上）。③ 記帳に混ぜた構成員の変更は、記帳の権限だけで受け入れられ、受け入れると帳簿を開けなくなった（`Domain.Book.AuthoredTx.requiredPermissions`・`Domain.Book.Admission`） | — | 6.22.2・MB2。FR-MEM-003・FR-MEM-005 |
| T9-14 | 並行する構成員の変更の扱い | 完了 | 役割を下げられた端末の記録にも失効と同じ境界を当てる（MB6）。解決で外した系列でも、権限を取り上げる変更は効き続ける（MB3、`Domain.Book.Withdrawal`）。並行して互いを失効させたら、届いた順によらず両方が効く（MB7。鍵の版は、失効の記録が進めた版まで）。書いた端末の権限は、祖先だけを再生した帳簿で判定する。同じ受信の中で登録された端末は、自分の権限の由来を裏書きできない | — | eyrie の試作の 13 場面と 1,120 件のランダムな履歴で比べた。決まりは設計書 6.22.2・6.22.3・9.11.7、DEC-043 |
| T9-15 | 復旧の後の同期と、停止したパスキーのセッション | 完了 | eyrie との判定の比較（`packages/eyrie-comparison`）で見つけた三つを、落ちるテストで再現してから直した。① 復旧の記録を、ほかの端末が「構成員でない」と断り、復旧した帳簿が同期できなかった。復旧で登録される端末自身が書いたものに限り、Root 鍵の署名で受け入れる（`Domain.Book.AuthoredTx`・`Store.Object`）。② 復旧の後に加わった端末の裏書きと、自動の統合を、失効した端末のものとして断っていた（`Domain.Book.Revocation`）。③ 停止したパスキーで始めたセッションが、停止を知った後も期限まで使えた（`Domain.Actor.Approval`） | — | FR-MEM-003・9.8.5・AU4・AU10 |
| T9-16 | 失効と復旧を妨げる攻撃 | 一部 | eyrie との比較と、その見直しで見つけたものを、落ちるテストで再現してから直した。① 互いに疑わせる二つの登録で、失効を数えさせず、失効した端末の記録を受け入れさせられた（`Domain.Book.Revocation`）。② 祖先が知る失効の前の Epoch を名乗れた（`Domain.Book.AuthoredTx`）。③ 断られた失効が、ほかの端末の正当な記録を止めた（`Domain.Book.Admission`）。④ 並行する役割の変更で、失効させた端末の権限を疑わせられた（`Domain.Book.Revocation.Grounds`）。⑤ 失効させた端末の役割を先に下げると、その失効と新しい鍵を受け取らせないようにできた（`Domain.Book.Admission`・`Domain.Membership.Pairing`）。⑥ 鍵を配らない更新の記録と、互いの失効による分岐で、復旧コードでも帳簿を戻せなくできた（`OpenBook.Peers.Recovery`・`Domain.Book.Branch`）。⑦ 攻撃がなくても、ほかの端末が書いた記録のある帳簿を、復旧コードで開けなかった（`Membership.Signers`） | 同じ番号の偽の鍵、最上位の鍵の使い回しは、今の形式では防げない。eyrie の形式で起こさせない（`packages/eyrie/docs/design/08-owl.md` の 8.9） | DEC-043・MB4・MB7・CR4・9.8.5 |

## Phase 10：CLI・受入・性能・公開ドキュメント（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T10-01 | TUI：帳簿の作成・取引の記録・仕訳の取消・仕訳の一覧 | 完了 | `Interface/*`。仕訳帳（借方/貸方・取引先・摘要・税区分・証憑・状態・単位・詳細ペイン・絞り込み・件数/合計）、財務画面11タブ（月次・試算表・総勘定元帳・補助元帳・BS/PL・未処理・証憑確認・消込・管理会計・監査）、管理会計画面（予算予実・費用配賦・資金繰り予測タブ、対象期間・科目・部門・予算と版の選択）、出力ウィザード（提出先・目的・期間・範囲・欠落・要確認・保存場所の確認）、取引情報＋仕訳明細表入力（複数明細・補助科目・部門・税区分/税額・支払期日・証憑・消込対象）、日本語業務語、下書き初期値と確認画面、Enterは次欄・Ctrl+S送信（IME衝突回避）。実端末でのIME・全角幅の目視確認済み | — | 財務レビュー改善第1弾 |
| T10-02 | TUI：設定（言語・カラーテーマ・通信の表示の秒数）と日英の表示 | 完了 | `Interface/Preferences`・`Catalog/*`。初期設定は日本語・業務用標準テーマ（Retroは任意）、ヘルプは現在画面優先。実端末でのテーマ・全角幅の目視確認済み | — | 財務レビュー改善第1弾 |
| T10-03 | TUI：右下の通信の表示と、画面の遷移を待つ間の処理中の表示 | 完了 | `Presenter/{Network/Pulse,Activity}`・`Tui.transit`（測定と完了の行は `transitResult`、同期・非同期の例外の区別を含めてテスト）・`View/Network/Pulse`（行の並びのテスト） | — | — |
| T10-04 | 説明系の読み取りモデル：trace・graph・explain（`*Explanation`）（6.13） | 完了 | `Query/Traceability`（Tx 履歴から関係を導出し、記録 Tx・終了 Tx・取消訂正の理由・不足を刻む射影、方向・深さ・関係/種類/期間フィルタ・上限・過去時点の探索、由来経路、参照完全性・循環の検出）・`Query/Explanation`（残高・判断・表示行・未消込明細・任意記録の説明）・`owl trace`・`owl graph`・`owl explain`（`Interface/{Controller,Presenter,Catalog}/Traceability/Explain`、`messages/traceability/explain/`）・`owl graph` の `--relations`・`--kinds`・`--period`（`Interface.Cli.GraphFilter`）・TUI の説明画面（`Controller/Traceability/Browse`・`View/Traceability/Browse`、仕訳の一覧と財務画面の `x`） | — | — |
| T10-05 | 参照・ラベル・log・意味的差分（6.14） | 完了 | `Query/History`（記録時点・認識時点）・`Query/Reference`（Tx・ラベル・`close/…`・`report/…`・`@日時` の解決、曖昧は拒否）・`Domain/Label`（変更・削除できないラベル、別系列の同名は両方残し参照で拒否）・`Application/{Port,Command}/History/AttachLabel`・`Query/Log`（位相順、統合・解決 Tx、端末・理由・ラベル・触れた記録）・`Query/Diff`（追加・欠落 Tx、科目・会計要素・損益の前後）・`owl log`・`owl label`・`owl diff`（`Interface/Controller/History/Manage`・`Presenter/History/{Log,Label,Diff}`・`messages/cli/history/`） | — | Attestation は一覧に示さない（6.14.2） |
| T10-06 | 11.2 のコマンド（`owl init`・`taxpayer`・`status`・`doctor`・`account`・`period`・`policy`・`opening`・`evidence`・`import`・`match`・`add`・`event`・`decide`・`review`・`journal`・`post`・`reverse`・`amend`・`assess`・`items`・`asset`・`clear`・`reconcile`・`show`・`find`・`log`・`label`・`trace`・`graph`・`explain`・`diff`・`check`・`close`・`report`・`export`・`compliance`・`storage`・`peer`・`sync`・`backup`・`restore`・`migrate`・`cache`・`redact`・`unlock`） | 完了 | 起動引数・帳簿の保守・`serve`・`sync start / stop / status`・電子取引の原本取込、検索、保存先、検証、調査向け出力、索引再構築・`log`・`label`・`diff`・`status`（`Query/StatusView`：取込・会計・証憑・期日超過・法定保存・下書きの規則の件数と次の操作）・`doctor`（UX-022：端末の ID・同伴の実行ファイル・鍵・正本・残ったロック・同期のプロセスの診断と直し方）・記録の操作（`Interface/Cli/Operation`・`Interface/Controller/Book/Operate`・`messages/cli/operation/`）：`close`（月・年度）・`period add-year / reopen`・`asset register / available / establish / revise / depreciate / dispose`・`report finalize / approve / issue`・`clear`（記録・取消・訂正）・`reconcile start / pair / unpair / justify / confirm`・`taxpayer register / profile add / correct / method select`（納税者のユースケース `Application/{Port,Command}/Taxpayer/*` を追加。方式の評価は規則の版・出典・確認日と、税務当局の判断ではないことを示す）・`event confirm / discard / retract / link / unlink`・`match confirm / reject / duplicate / ignore / unresolve`・`evidence link / unlink / supersede / withdraw / waive / revoke-waiver / counterparty`・`journal new / edit / add-line / edit-line / remove-line / discard`・`opening`・`post`・`reverse`・`decide confirm / withdraw`・`assess confirm / withdraw`・`add`（画面の取引の入力欄と読み方・検証を共有）・`import`（明細のファイルの取込 `Infrastructure.Statement`：取込プロファイルの文字コード（UTF-8・CP932）と区切りで読み、証憑として登録して取込のユースケースへ。`import profile` でプロファイルを定義）・`show`（`owl explain` の記録の説明）・`event edit / revise`・`decide new / supersede`（`--propose` で提案）・`assess error / materiality / supersede`・`policy adopt`・`book rename / entity / currency / time-zone`・`report restate / retro / reclassify`・`evidence confirm-fields`・記録を読むコマンド（`Interface/Cli/Listing`・`Controller/Book/Listing`・`Presenter/{Table,Book/Listing}`、`Query/{RecordSearch,StatementTable,PreservationView}`）：`find`・`items`・`review`・各記録の `list / show`・確定しない `report tb / bs / pl / journal / ledger`・`compliance status / retention / rules`・`amend`・`post --all-valid`・`compliance classify / oblige / recalculate / release / measure / practice / reassess`・`redact --original`・`status --period` | — | 自由記述の値の抹消は T5-09 |
| T10-07 | 出力の形式・エラー表示・終了コード（11.4〜11.6） | 完了 | 起動の引数の誤り（終了コード 2）。失敗の表示はコード・何が・なぜ・どう直すか：仕訳と入力の詰め替えは規則ごとの文言（`Catalog/Failure/{Journal,Request}`）、それ以外の規則は付録 D の全コード（`Interface.Catalog.Failure.Rule`。表との一致を `RuleSpec` で検査）からコード・対応する不変条件・要件・直し方を示す（`Catalog.Failure.ruleExplanation`、`messages/failure/` の `RuleWhy`・`RuleFix`）。付録 D にない規則は名前だけ | — | — |
| T10-08 | 出力（`owl export`、CSV・JSON） | 完了 | `Query/Export`（仕訳明細・確定報告の表示行・追跡ノード/関係・全体（仕訳・マスタ・報告・証憑メタデータ・関係に加え、資産・消込・照合・契約・納税者・法定保存・保存先・構成員。集約はドメインの型の `Data` から欄名を取って写す `recordValue`）の構造化モデル、期間/科目（子孫）/取引先フィルタ、欠落の列挙）・`Infrastructure/ExportFile`（CSV は BOM 付き UTF-8・CRLF・日本語見出し行で Excel で開ける、CSV 引用と数式注入防止、JSON 整形、金額は最小単位の文字列、上書き・帳簿内書込の拒否）・`owl export journal\|report [REPORT]\|trace [ID]\|all`（`--format`・`--out` 省略時は標準出力・`--period`/`--from`/`--to`/`--at`/`--account`/`--counterparty`、平文と欠落を標準エラーに明示）。CSV 列は日本語列名（金額は単位付き）、仕訳は借方/貸方金額・貸借区分・消費税区分・証憑ファイル名・要確認/要確認理由/根拠/導出方法を保持し、金額は通常残高側を正、消費税は課税標準額/消費税額/控除税額に分離、期間指定は全集計に一貫（取引日未記録は要確認として明示）。TUI 出力ウィザード（T10-01）からも書き出せる） | — | hledger は T12-02、専門家向け資料は T12-03。trace/all の射影の性能は T10-12 |
| T10-09 | 受入の筋書き（25.7）と AC-001〜AC-099 | 完了 | 受入の筋書き [`test/Acceptance/ScenarioSpec.hs`](../../test/Acceptance/ScenarioSpec.hs)（証憑と会計の双方向の追跡・未決済の債権債務のある締め・締め時点の報告の再現・帳簿価額の追跡・未対応の評価の制約・通信なしの記帳）と各テストの AC の ID。対応表 [`test/Acceptance/Coverage.md`](../../test/Acceptance/Coverage.md) は `ci/acceptance.py` がテストの説明文（Haskell・Rust・結合テストの Python）から作り、`just lint` が一致を確かめる。AC-001〜AC-099 はすべてテストがある | — | — |
| T10-11 | 性質テスト P-01〜P-24（13 章） | 完了 | P-01〜P-24 すべて。P-04（取込・転記・償却・締めの冪等性）・P-05（統合の順序非依存）・P-06・P-08（モデルに基づく操作列の後の整合性の検査）・P-07（符号化の往復と Int64 超の金額）・P-10（記録時点の過去の再現）・P-11（仕訳から事実への到達）・P-12（通貨）・P-13（取込の行）・P-14（キャッシュの分割点）・P-15（定額法）・P-16（判断規則の候補）を追加。最初から通った性質は変異テストで確かめた | — | 痩せ版の範囲は完了 |
| T10-12 | 性能の測定（12.4） | 完了 | `bench/`（tasty-bench：実行時間と割り当て量。`just bench-save`・`just bench-compare`）・`bench/Scale.hs`（`just scale <件数>`：合成した確定仕訳で status・trace・report・check（warm と cold）と最大メモリを 12.4 の目標と並べて示す）。Windows では目標に基準時間（全オブジェクトのファイルを読むだけの時間）を足して示す。10,000 件の結果を設計書 12.4 に記録 | — | 規模 L の測定では、追記の時間と最大メモリ（12.4）を見直す |
| T10-13 | 公開ドキュメント（12.7） | 完了 | `README.md`・`LICENSE`（Apache License 2.0）・`CHANGELOG.md`・`docs/{data-format,accounting-scope,compliance,security,backup,redaction,known-issues}.md`。`owl --help` | — | 既知の問題は残りの課題に合わせて更新する |
| T10-14 | 処理時間の表示：全体の時間と件数（11.7.3、UX-020） | 完了 | `Infrastructure/Timing.timed`（単調な時計・`evaluate . force`）、TUI の遷移（`Tui.transitWith`）が測り、右下に完了の行（処理の名前・探索検索の件数・小数第 2 位までの秒数、通信の行と同じ段で薄くなって消える。`Presenter/Activity.presentCompletion`・`messages/activity/`）。DTO への `NFData` の導出は行わない（11.7.3 を改訂） | — | — |
| T10-15 | 処理時間の表示：内訳（読込・再生・保存・照会）（11.7.3） | 完了 | `TimingSink`（`OpenBook` が持ち、開き直しても引き継ぐ）に読込（読み出し・復号・署名の検証）・保存・照会の問い合わせを書き、完了の行に測った段階だけを括弧で添える。再生は遅延評価のため測らない（11.7.3 に明記） | — | — |
| T10-16 | TUI：マスタ画面（拠点・科目・取引先・仕訳辞書のタブ）、全画面共通の `m`、受理キーから生成する下部のキー案内（11.7、FR-MST-006） | 完了 | `Query/MasterView`（科目表・拠点・取引先の一覧。科目は残高・通常残高側・直近明細の税区分・表示区分・階層、取引先は支払条件・インボイス確認状態、仕訳辞書は明細表）・`Interface/{Controller,Catalog,Presenter,View}/Master/*`・`Tui`。AC-097。実データ量での表示確認済み | — | 法人向け初期科目・純資産統一を含む |
| T10-17 | TUI：マスタの項目を受ける入力欄の候補と、`Ctrl+Space` で重ねて開くマスタ（11.7、FR-MST-007） | 完了 | `Query/MasterView`（`suggest*`）・`Interface/Controller/Master/Lookup`・`Interface/{Catalog,Presenter,View}/Master/Lookup`・`Interface/Forms`（`fieldLookup`）・`Tui`。AC-098。手元の端末で `Ctrl+Space` の届き方（`Ctrl+@` も受け付ける）を確認済み | — | — |
| T10-18 | TUI：マスタ画面からの拠点・科目・補助科目・取引先の登録・変更・使用の停止と再開（11.7、FR-MST-008） | 完了 | `Interface/{Controller,Catalog,Presenter}/{Master,Chart}/*`（ユースケースごと 18）・`Interface/Forms`（`masterForm`）・`Tui`。AC-099 | — | 仕訳辞書の編集は T11-01 で実装 |
| T10-19 | 法則の棚卸し（13.18）：成り立つ条件・破れる所・検査の対応 | 完了 | 並行する Tx の順の入れ替え（`IndependenceSpec`）、関係の記録 Tx・終了 Tx（`TraceabilitySpec`）、解決を挟むキャッシュ（`StoreSpec`）。割合の確認が失敗にならない性質テストを直し、`ci/style.py` で検出する | — | 解決の欠陥（T9-11）が見つかった。基準の間の法則は T23-02・T23-04 |
| T10-20 | 読む部分を引数で限る射影（`Reads`、6.13.1） | 完了 | `Domain.Shared.Reads`、`Query.TracePart`（部分・範囲の中の記録・イベントが変える部分）。関係とノードのグループは状態を受け取らない。読まれない文脈のイベントでは何も導出し直さない（`TraceabilitySpec`・`ReadsSpec`） | — | T10-04、T23-02・T25-02 の前提 |
| T10-21 | メモリ：読み込んだ値の計算を先送りにしない（12.4） | 完了 | 復号した値の部品をその場で計算し終える（`Codec.Stored.settled`・`settledList`）。`StoredTx`・`TxBody` の欄を正格にし、ハッシュの 16 進も作るときに計算し終える。開いた帳簿のヒープをたどるテスト（`Support.Heap`・`CacheSpec`）。10,000 件で、残る量は 849 → 71 MiB（キャッシュなしは 390 → 41 MiB）、最大量は約 2.2 → 約 0.7 GiB、開く時間も短くなった | — | T5-08・T10-12 で約束した最大メモリの見直し。規模 L の測定は T10-23 |
| T10-22 | メモリ：キャッシュに何を保存するか（9.13.1） | 完了 | 再生した状態の保存をやめ、検証の証明だけを保存して毎回再生する（`Store.AttestationCache`）。Pack を一つずつ読んで復号し、終わったバイト列を手放す。各集約の状態の欄を正格にし、反映の連なりを溜めない（`CacheSpec`）。混合の 100,000 件で、開く時間は 12.2 → 3.5〜3.8 秒、最大量は 6.4〜8.1 → 1.1〜1.6 GiB、残る量は 805 → 459 MiB。`owl check` は証明を使わず全件の署名を検証する（以前は省いていた。`SnapshotSpec`）。応答の短縮 ID は、1 件の表示のために全件を並べ替えない（100,000 件で、記録 1 件の応答は 202 → 50 ミリ秒。`IdResolutionSpec`） | — | T10-21 の後の見込み（キャッシュがある方が速い）は 10,000 件の仕入だけの帳簿のもので、混合の 100,000 件では逆だった |
| T10-23 | メモリと時間：記録の写し（9.13.5） | 完了 | Pack ごとに、検証と変換を終えた Tx を、端末の鍵で封をした速く読める形で `.owl/cache/records/` に置く（`Codec.Compact`・`Store.RecordCopy`・`Store.Tx.Load`）。全 Pack のハッシュの照合と全件の再生は続ける。今の Pack に対応しない写しは開くたびに消し、抹消では `.owl/cache` ごと消す。`owl check` は写しを使わず、違えば作り直して知らせる。100,000 件で、開く時間 3.5〜3.8 → 1.1 秒、`owl status` 3.9 → 1.3 秒、残る量 459 → 369 MiB、開くときの最大量 1.1〜1.6 GiB → 845〜1,001 MiB（12.4） | — | 最大量は 1 GB の前後で余裕がない。`trace` は T10-24。eyrie の写しの設計の材料になる |
| T10-24 | `owl trace`：1 件の照会で読む範囲を限る（6.13.6） | 完了 | 届く範囲を先に見つけ、その分だけに Tx を刻む（`Query.Traceability.Nearby`）。`owl trace`・`owl graph` で使い、記録軸の時点・共有するマスタ・`owl explain`・書き出しは全体の射影のまま。ランダムな履歴と、すべてのノードを起点に、全体の射影からの探索と等しいことを確かめる性質テストがある。100,000 件で 5.8 → 2.0 秒、最大量 2.3 → 約 1.05 GiB。確定報告書のある帳簿では 7.8 → 4.3 秒（12.4） | — | 目標に届かない分（確定報告書のある帳簿、1 GB）は T10-25 |
| T10-25 | 規模 L の残り：`owl trace` の流し読みと、開いた帳簿が抱える量 | 完了 | 流し読みと刻印で、報告書の行への寄与を、届いた明細の分だけ作る（`Query.Traceability.Groups.selectStateEdges`）。確定報告書の寄与明細を、メモリの中で詰めて持つ（`Domain.Reporting.Contributions`。正本の形式と digest は同じ）。報告書 3 通のある 100,000 件で、`owl trace` 2.9〜3.0 → 2.1 秒（答えは同じ）、残る量 451 → 392 MiB、最大量 1.3〜1.4 → 1.1〜1.2 GiB（12.4） | — | 目標（2 秒・1 GB）にはわずかに届かないまま区切った。Tx の本文を抱え続けない案は試作で測った：残る量は 392 → 320 MiB にしか減らず、`owl trace` は 0.6 秒遅く、最大量は約 1.75 GiB に増える。この形では入れない。履歴の要らない照会だけ順に読んでは手放す案（開くときの最大量 0.8 GiB、時間は約 1.5 秒）は未決定。状態の分割と仕訳の列での持ち方は、eyrie を作りながら決める（`packages/eyrie/docs/requirements.md` 10.3）。法定検索の索引を置き換えるなら、全件の走査と一致する性質テストと DEC-041 の改訂を先に行う |
| T10-26 | 確定報告書のある帳簿：大きい記録をすぐ Pack にし、探索を表示行で止める（9.5.4・6.13.3） | 完了 | 1 MiB 以上のオブジェクトは、書いた・受け取った直後に 1 件で Pack にする（`Store.Pack.packLarge`）。`owl trace`・`owl graph` は、起点が表示行でなければ、表示行からその構成要素（合計された明細・内訳の行）へ下らない（`Query.Traceability.Explore.leavesBy`）。報告書 3 通のある 100,000 件で、開く時間 2.7 → 1.2 秒、最大量 2.8 → 1.2 GiB、`owl status` 2.9 → 1.4 秒、`owl trace` 7.1〜7.5 → 2.9〜3.0 秒（11,040 → 95 行）（12.4） | — | 目標に届かない分は T10-25 |

## Phase 11：仕訳辞書（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T11-01 | 仕訳辞書（JournalTemplate、6.23.4。MS8） | 完了 | `Domain/JournalTemplate` 集約・参照検証・展開（下書きのみ）、Book 統合・Codec、Application 5 入口、Query、TUI マスタ画面の仕訳辞書タブでの編集と `a` 展開、明細表表示（借方/貸方の業務語・科目名・取引先名）・CLI `owl master template`・`owl export all` と trace の TPL ノード・拒否の説明の文言（`Catalog/Failure/Master`、拠点・取引先と共通） | — | — |

## Phase 12：税務調査向けの出力・hledger 形式の出力・専門家に見せる資料（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T12-01 | 完全な税務調査向けの出力（会計記録・判定・訂正の履歴・監査の証跡） | 完了 | `owl export inspection`（JSON／テキスト。仕訳・マスタ・報告・証憑メタデータ・判断の詳細・税務判定と登録確認（規則の版・出典・確認状態）・法定保存の分類／義務／措置／申告／評価・納税者属性・採用規則・訂正／反対／調整の履歴・監査の証跡（trace）・要確認一覧・平文と保証でない旨の注記。原本は含めず欠落を明示。集約の区画は `all` と同じ分類表で出し、原本の保存先は封をした所在と保管者を除いて観測状態・時刻・検証記録を示す。同梱の貸借対照表は派生の利益行で貸借を合わせる）と、`owl compliance export` の一式（README 表紙：対象法人・期間・件数・欠落・検証結果・ファイル一覧とハッシュ・検索方法・原本対応表、原本は連番_取引年月日_取引先_元の名前.拡張子の人間向けファイル名、`index.csv` 日本語列（分類・検証結果・文書種別・発行者・受領者・消費税額・関連仕訳・勘定科目・要確認）、仕訳帳・総勘定元帳・試算表・貸借対照表・損益計算書の人間向け CSV 同梱、`complete.json`）。科目・取引先の部分フィルタは黙って無視せず拒否 | — | 実地の税務調査での受領確認は未検証 |
| T12-02 | hledger・Beancount 形式の出力 | 完了 | `owl export hledger`（journal 形式、hledger.org の journal manual／SPEC-journal 2026-12-19 確認。借方正・貸方負で取引内合計ゼロをテスト検証、階層科目名、区切り文字・連続空白・改行の置換、確定は `*`、下書きは `!`、先頭の括弧は空の取引コードで守り、メモの角括弧は全角に置換、実 hledger 1.30.1 で check・descriptions・tags・balance を検証、貸借不一致の下書きは除外して件数を明示、取引先・メモ・owl の ID はタグコメント、欠落（判断の根拠・関係・原本・明細の付随情報）を明示）。`owl export beancount`（beancount.github.io の Language Syntax 2026-12-24 確認。科目は根＋科目コード、名前は open のメタデータ、取引先・メモ・owl の ID はメタデータ、実 Beancount 3.2.3 の bean-check で検証） | — | 金額は最小単位整数＋通貨コードで、hledger は commodity 指示で小数なし表示に固定（JPY に補助単位はない） |
| T12-03 | 専門家に見せる資料（6.19.6、FR-RUL-007：青色申告決算書・消費税申告・法人の決算書と内訳明細書などに対応する数字と根拠。任意の出力で、どの操作の条件にもしない） | 一部 | `owl export advisor [blue-return\|income-expense\|corporate-statements\|account-breakdown\|business-overview]`（JSON／CSV／テキスト。要確認を先頭に、各数字に導出方法・構成仕訳・明細数を添え、確定仕訳のみ集計、消費税は記録された税務判定の集計のみで判定なき数字は作らない。申告書の様式そのものは作らず、専門家の保証・税務当局の認定でない旨と、任意の出力でどの操作の条件にもならない旨を明記。書類名・付表名の一次資料は国税庁の様式一覧（2026-12-19 確認、出典 URL を資料に含む）。青色申告決算書・収支内訳書は、様式が対象とする 1 年分の範囲で、欄の名前と科目名が同じものと書き方から読み取れるものだけ欄対応を付け、他は未確定のまま。貸借対照表系は期首残高と派生の利益行で貸借を合わせ、法人の決算書は純資産の変動を科目・仕訳ごとに示す。CSV は日本語列名・BOM 付き、金額は通常残高側を正、消費税は課税標準額/消費税額/控除税額に分離、期間指定は税務判定の集計にも一貫し、要確認・根拠・導出方法を CSV でも保持。TUI 出力ウィザードからも書き出せる） | 勘定科目内訳明細書は内訳書の名前に対象科目が書かれたものへ対応付け。残り：消費税申告書（付表の欄は千円未満切捨・税率別・控除計算後の額で、判定の集計をそのまま当てられない）、法人事業概況説明書の主要科目（千円単位・申告調整後の額）、様式の空欄に科目を設ける欄の対応 | — |

## Phase 13：Full Mesh・Discovery Lease・Actor/承認（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T13-01 | 10 台規模の Full Mesh | 完了 | 接続計画 `hushway::mesh`（発見の重複除去・自端末／未指定アドレスへの接続拒否・容量・期限・失敗時の指数バックオフ・認証済み重複接続の決定的な解消・認証済み相手への再接続抑制）と node への組み込み、10 台の全結合のシミュレーション（45 接続）、Docker の 10 台での実 QUIC・mDNS による発見・全結合・同時の記録と同期・一つの履歴への収束（`just e2e`）、統合の順番（9.11.7） | — | 物理的に別の機器での確認はしていない（コンテナは Linux だけ） |
| T13-02 | 所在の共有と Discovery Lease（6.21.5） | 完了 | Lease の判定（組織・帳簿・保存先への束縛、世代によるフェンシング、期限・時計のずれ、同じ世代の競合の不信、再走査の理由）と候補の絞り込み（全体のハッシュだけで同一と確定）、署名付き告知の検証（構成員の署名鍵・Epoch・範囲）とローカル保存、Gossip／IPC での中継（認証済み接続だけ、hushway は中身を解釈しない）、担当の取得（`claimLease`）。走査側は Phase 16 で実装（`owl storage scan`：担当判定→告知→hushway 走査→全体ハッシュで特定した所在と検証の記録。他端末が担当の間は `--force` の明示要求だけ再走査）。Docker の 10 台で、同期のプロセスによる告知の伝播と、重複しない走査を確認（`just e2e`） | — | — |
| T13-03 | hasskey の API の追加（呼出し側のチャレンジ・assertion の取出し・保存した assertion の再検証、6.25.10） | 完了 | `authenticateChallenge`・`AssertionEvidence`・`verifyEvidence`・`es256KeyBytes`／`es256KeyFromBytes` | — | — |
| T13-04 | 利用者と本人確認（ActorRegistry・`ActorClaim`・承認の検証・Quarantine の「承認」・`owl actor`、6.25） | 一部 | ActorRegistry の Book 統合（Membership と同じ Epoch、サインイン／アウトは Epoch を進めない）、`ActorClaim` の Tx 形式（名乗りは従来形式のまま）と承認・所有の証明のダイジェスト、`credentialProofs` の保存、hasskey による証拠の検証（RP ID・UV・署名）と登録・認証の IO、下書き→承認→確定の二段実行（失敗時は変更しない）、承認必須の操作の確定時の強制、受信側の検証（Quarantine の承認段と読込時の検証：改変・移し替え・停止後の承認・証明の欠落・承認なしの必須操作を拒否。停止した利用者・パスキーに頼る Tx が停止の前の Epoch を名乗る場合は、停止の Tx か書いた端末以外の有効な端末の Tx の祖先にあるときだけ昇格：AU4・DEC-043、`beyondRevocation`）、`owl actor setup / invite / join / list / show / role / retire / passkey revoke / policy` と `owl signin / signout / whoami`、既定の利用者の設定と端末ローカルのセッション、主体の段を区別する表示、TUI のサインイン画面、任意の承認 `--approve`、復旧と鍵の更新への承認・パスキー初期化の組み込み、通常の記帳コマンドへの主体の段の反映 | 実機のスマートフォンでの登録・サインイン・承認（証拠の検証は固定鍵で作った本物の形の証拠で確認） | — |

## Phase 14：スキャナ保存・インボイス・仕入税額控除・判断規則・特定電磁的記録（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T14-01 | スキャナ保存の評価 | 一部 | スキャン情報（解像度・階調・色調・大きさ・機器）の記録（`ScanInfo`、証憑登録リクエストから渡せる）、重要書類／一般書類の区分と規則（施行規則第2条第6項・第7項、200dpi・256階調は規則データ）による評価、紙原本廃棄の要件判定（廃棄は勧めない）。一次資料：e-Gov 電子帳簿保存法施行規則（2026-12-19 確認） | 書類区分の対応付け（銀行明細・カード明細・支払通知・貸方／借方通知書を重要書類とした点）は国税庁案内の例を広げた設計判断で yu レビュー待ち。検索要件は、検索条件にする記載事項がすべて確認済みのときに満たす（ダウンロード要求対応による緩和は未評価）。CLI/TUI 表示 | — |
| T14-02 | インボイス制度の登録状況 | 一部 | 登録状況の確認記録（形式検証と実在確認の区別、確認日時・参照元、取引時点の判定、最新確認の優先と履歴保持）、適格請求書の記載事項評価（発行者・登録番号・取引年月日・取引内容・税率別内訳・合計。未確認抽出と内訳不一致は要確認）。一次資料：国税庁 No.6497・インボイス Q&A 問113（2026-12-19 確認） | 公表サイトへの実照会連携は作らない（利用者が確認を記録する）。受領者名は簡易適格請求書等で不要なため注記のみ（yu レビュー待ち）。CLI/TUI 入口 | — |
| T14-03 | 仕入税額控除と経過措置 | 一部 | 登録状況で分ける控除判定（適格請求書等保存方式／経過措置 80・70・50・30% と相手別上限 10億円→1億円。割合・期間・上限は規則データ、境界日テスト済み）、前提未回答は要確認・否認は控除不可、簡易課税・2割／3割特例・免税は対象外、丸めは一度だけ記録、再評価は置き換え記録。一次資料：国税庁インボイス Q&A 問113（令和8年4月改訂、2026-12-19 確認、消費税法第30条第7項・平成28年改正法附則第52条・第53条） | 少額特例・古物商特例等の例外は未評価（警告なし）。CLI/TUI 入口 | — |
| T14-04 | 判断規則と自動提案（6.7.5） | 一部 | 判断規則を会計方針の版の一部として保持（条件＝事実の種類・取引先・摘要部分一致・金額範囲・観測元口座、結果＝処理区分と割合による明細雛形）、方針採用時の検証（重複・supported 外・借方貸方の割合合計）、純粋・決定論的な `applyRules`（複数一致では提案を作らない、並び順によらない）、帳簿からの提案入口（`ruleProposalFor`）。自動提案は確定しない | `autoConfirm` 規則の確定まで行う設計書 6.7.5 の記述と「利用者確認なしに確定しない」指示の緊張は yu レビュー待ち（現状は印だけ記録し確定しない）。提案を判断として記録する CLI/TUI 入口 | — |
| T14-05 | 特定電磁的記録（令和 7 年度改正）の税務上の効果 | 一部 | 制度の区別を一次資料で確認して実装（2026-12-19）：特定電磁的記録の効果は重加算税の10%加重措置の適用除外（電子帳簿保存法第8条第5項、令和9年1月1日施行、国税庁一問一答 問65・問79）、過少申告加算税の5%軽減は優良な電子帳簿（同法第8条第4項）、青色申告特別控除は令和8年分まで最大65万円・令和9年分から最大75万円（租税特別措置法第25条の2、国税庁 No.2072 と届出案内）。到達可能区分・対象可否を規則データと前提回答で判定し、未回答・保存措置記録なしは要確認 | 個人事業者の重加算税除外は令和8年分からと案内されるが法施行は令和9年1月1日のため、令和8年分の判定は要確認にしている。CLI/TUI 入口 | — |

## Phase 15：管理会計（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T15-01 | 明細の分類 `LineTags`（拠点・部門・分析軸）、勘定科目ごとの要否、割当の変更、`DimensionView`（6.24.1。MG1〜MG5） | 完了 | `Domain.Management.Tags`（`LineTags`・`Axis`・`AxisRequirement`）、明細への組込み、勘定科目の要否（`SetAxisRequirement`）、転記検証（MG2・MG3）、分析軸と値の集約・使用停止、再分類イベント（MG4）、`DimensionView`（未割当明示・残高照合・変更履歴）、Book 統合・Codec（イベント版 2、版 1 は既定値で補って読む）、失敗文言 E-MGT-001〜005、取引明細表入力での部門・税区分指定（Application DTO・TUI）、`owl dim`（軸・値の登録と変更・使用停止・科目ごとの要否・割当の変更・値ごとの集計）、明細での拠点・部門・分析軸の指定（コマンドの `--line` と取引の画面の明細表）、仕訳の出力の拠点・分析軸の列と `owl export all` への含有、失敗文言 E-MGT-021〜026・034〜039 | — | — |
| T15-02 | 部門と部門階層の版（6.24.2。MG6〜MG8） | 完了 | 部門集約、階層の版（循環・重複・未登録の拒否 MG6）、末端だけ割当可能（MG7）、部門ロールアップと組替え表示・拠点×部門集計（MG8）、取引明細表入力で部門コード/名称を指定、`owl dept`（登録・閉鎖・階層の採用・ある日の階層・部門ごとと拠点×部門の集計・組替え）、マスタ画面の部門のタブ（追加・閉鎖・上の部門の変更）、失敗文言 E-MGT-027〜033 | — | — |
| T15-03 | 定期取引と発生回の下書き（6.24.3。MG9・MG10） | 完了 | 定期取引集約（仕訳辞書参照・直接明細・周期・金額履歴・停止）、発生回の導出（月末寄せ）、下書き生成（`FromRecurrence`・転記キー・二重防止 MG9、確定しない）、`RecurringView`（未処理・仕訳への証憑の関連付け・記録した Tx）、取消・訂正した仕訳の回の扱い、毎回額の違う取引、`owl recurring`（登録・金額の変更・停止・下書き・まとめて下書き・照会）、仕訳の説明に元の定期取引を表示、失敗文言 E-RCR-001〜014、管理会計の画面のタブ（一覧と下書き）、発生回のベンチ（100 件・10 年分） | — | — |
| T15-04 | 逆仕訳の予定と期首の取崩しの下書き（6.24.4。MG11〜MG13） | 完了 | 仕訳への `ReversalPlan`、取崩し下書き（貸借反転・タグ引継ぎ・転記キー MG11・MG12、確定しない）、取消・訂正と同じ判断での予定取りやめ（MG13、Book の取消・訂正経路に組込み）、取崩しと元の仕訳の食い違いの拒否（MG13）と統合後の検査（CHK-INT-07）、`ReversalView`、予定の入力（`--reverse-on`。訂正後の仕訳を含む）、`owl reversal`（一覧・下書き・まとめて下書き・取りやめ）、管理会計の画面のタブ、説明での取消との区別（`TakesBack`）、失敗文言 E-JNL-029〜032・E-MGT-015〜020・E-SHR-011 | — | — |
| T15-05 | 確率的資金繰り予測：Kaplan–Meier・離散時間生存モデル・モンテカルロ法・初到達時刻・CFaR・バックテストと評価指標・`ForecastSpec`（6.24.7） | 完了 | `Query.Forecast` 純粋関数（Kaplan–Meier、補対数対数・person-period 集約・IRLS、SplitMix64 による再現可能なモンテカルロ、中央値と予測区間、期日ベース基準、初到達・資金不足確率と Wilson 区間・CFaR・期待ショートフォール・必要な流動性、学習不足時は確率的予測を出さない、MAE/RMSE/MASE/Brier/CRPS/Pinball/被覆率/較正、ローリングオリジン検証と「基準より改善した場合だけ採用可能」）、管理会計画面の資金繰り予測タブを TUI 本体へ組み込み（対象期間・科目・部門の選択付き））、帳簿からの入力（未消込明細・決済の履歴・現金の残高と、定期取引・契約の返済の予定。`Domain.Book.PlannedCash`）、CLI の入口（`owl forecast`）、取引先・区分ごとの推定（`Query.Forecast.Settlement`）、立った日に分かっていた値だけの説明変数、期日のみなし方と推定に使った記録の表示、その日までに記録した分だけで行う検証（6.24.7.6）、計算の条件と基準の Tx の表示（6.24.7.7） | — | — |
| T15-06 | 仮想帳簿（6.24.8。MG16・MG17） | 完了 | `Domain.Sandbox`（起点＋仮想帳簿だけの Tx、締め・報告版・Membership・利用者・抹消の拒否）、起点の祖先だけの再生、端末ローカル保存（`.owl/sandbox/`。署名・暗号化・親のつながりの検証）、使う帳簿の切り替え（読めなければ正本に切り替えず断る）、`owl sandbox`（作成・一覧・切り替え・差分・正本に戻す・破棄）、すべての出力の表示（CLI の先頭・画面の最上行の下・書き出すファイルの中身）、`SandboxView`（起点・差分・古さ）、失敗文言 E-MGT-009・040〜043 | — | — |

## Phase 16：探索エンジン・NAS/S3 Storage Provider（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T16-01 | Rust の探索エンジン | 一部 | hushway の保存先ファイル探索（`crates/hushway/src/discovery.rs`：再帰列挙・部分／全体ハッシュ・上限と打ち切りの明示・シンボリックリンクを辿らない・決定的な順序）と IPC（`ScanStorage`／`ScanResult`、候補は 256 件ずつ分割、owl 側で所在の形を厳しく検証）、`owl storage scan`（Discovery Lease の担当判定と告知、候補の絞り込みはドメイン、全体ハッシュ一致だけ所在と検証を記録、発見した所在は検証でも読める）。shittaka の探索・類似検索（Phase 21）とは別物で重複しない | 実 NAS／大規模保存先での走査性能、部分ハッシュによる事前絞り込み（現状は全体ハッシュを直接求める）、登録済み・索引済み候補の優先付け | — |
| T16-02 | NAS（SMB・NFS）・S3 互換の Storage Provider | 一部 | NAS（OS マウント済み SMB／NFS。同一性は方式・サーバー・共有名で、マウント先は同一性に含めない。`.owl-storage-id` マーカーで登録済み共有か確かめてから読み書きし、未マウントのフォルダは作らない。`owl storage add nas`、マウント先への取込は NAS の所在として記録）、S3 互換（SigV4 署名・PUT／GET／HEAD／一覧・バージョン管理の確認は応答で確かめられた場合だけ。認証情報は OS 資格情報ストアに保存し Tx・Manifest・ログ・平文設定に書かない。原本は原本ごとの鍵で暗号化し EEK で包んで置き、読み直して照合してから所在を記録する `owl storage put`。自動複製はしない）、接続設定は端末ローカル（`.owl/state/storage-providers.json`、認証情報なし）。検証はフォルダと疑似 S3 サーバーまで | 実 SMB／NFS・実 S3／R2 への接続、HTTPS 輸送（証明書検証を含む TLS の直接依存の判断待ち。現状 https のエンドポイントは黙って平文に落とさず未対応として拒否）、Windows の S3 輸送（`network` 非依存のため未対応）、S3 認証情報の受け渡し方法（現状は登録時の環境変数 `OWL_S3_ACCESS_KEY_ID`／`OWL_S3_SECRET_ACCESS_KEY` から OS 資格情報ストアへ移す） | — |

## Phase 17：予算・費用配賦・資金繰り予測の高度なモデル（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T17-01 | 予算と予実差異（6.24.5） | 一部 | `Budget` 集約（版の追記・会計年度の一致検証）、`BudgetVarianceView`（確定／下書き実績の集計、予算にないセルの実績も表示、比率は有理数）、管理会計画面の予算予実タブ（表・達成率メーター・推移）を TUI 本体へ組み込み（対象期間・科目・部門・予算と版の選択、財務画面の管理会計タブ（部門別損益）からも到達可能） | 予算の入力画面 | — |
| T17-02 | 費用配賦（6.24.6。MG14・MG15） | 一部 | `AllocationRule` の版、`calculateAllocation`（有理数・端数配分・MG14 の性質テスト）、`draftAllocation`（配賦元実績から下書き、転記キーで二重防止 MG15）、`AllocationView`、費用配賦タブ（表・構成比メーター、配賦基準値・端数処理前配賦額の表示）を TUI 本体へ組み込み（対象期間・科目・部門の選択付き） | CLI 入口、配賦基準値の入力画面 | — |
| T17-03 | 多状態モデル・BSTS・階層ベイズ（6.24.7.3・6.24.7.5） | 一部 | `Query.AdvancedForecast`：競合リスクの累積発生（Aalen–Johansen）、吸収マルコフ連鎖（基本行列・吸収確率）、部分決済比率、階層ベイズ離散時間ハザード（変量効果の部分プーリング、Metropolis-within-Gibbs、決定的シード）、BSTS（局所線形トレンド＋季節、カルマンフィルタ、予測区間）、複合ポアソン、採用ゲート、資金繰り予測タブ（区間の帯・スパークライン）を TUI 本体へ組み込み（対象期間・科目・部門の選択付き） | スパイク・アンド・スラブの説明変数選択、収入・支出の誤差共分散、帳簿からの入力組立と CLI 入口、実データでのバックテスト | Scott & Varian (2014)、Aalen & Johansen (1978)、Saini et al. (2024) |

## Phase 18：契約台帳・期限エンジン（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T18-01 | 契約台帳（6.26、FR-CTR-001〜004） | 一部 | Contract集約・イベント・状態・Codec・Book統合、契約書の証憑の紐付け・解除（CT5）、Application層（取引先は短縮IDで解決）、CLI（`owl contract`）、マスタ画面の契約タブ（追加・変更・解約・証憑の紐付け・解除）、テスト | 契約の支払条件から定期取引を作る機能（6.26.6） | — |
| T18-02 | 期限エンジン（6.27、FR-DLN-001〜005） | 完了 | 導出・DeadlineView（採用した規則の組から供給、未採用は明示）、期限規則10件の同梱（組の版 `jp-2026.17`、条項・出典・確認日付き）と `owl deadlines adopt-rules`、休日繰り延べ（国税通則法第10条第2項等、祝日データ2024〜2027年・範囲外は要確認）、完了記録・取消（導出できない期限の完了はドメインが `UnknownDeadline` で拒否。期間を区切って探さない）、CLI（`owl deadlines`）、マスタ画面の期限タブ、テスト | — | 能動的な通知は含まない（一覧表示まで）。消費税の中間申告・所得税の予定納税・源泉徴収・地方税・課税期間特例は条件付き・対象外として6.27.5に明記。祝日データは2028年以降の更新が要る |

## Phase 19：制作資産・補助金・法人化/承継・関係当事者・源泉徴収/申告・主体/承継アクセス（一部）

薄く実施する範囲に絞った（2026-12-20 精査）。法人化・収益・支払い・補助金という発生していない事実への先回りになる項目は後回しとし、発生した時点で一次資料で裏取りして作る。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T19-01 | 制作プロジェクトと制作費の資産計上（ProductionProject・判断記録・Asset連携、6.28） | 一部 | ProductionProject集約（登録・状態遷移PD1・中止理由PD3・制作費記録と累計）・イベント・Book統合・Codec・テスト | 資産計上・Asset連携（PD2）と判断記録は収益化の時点で一次資料（法人税基本通達等）で裏取りしてから。Phase 22制作台帳との接続も後段 | 薄く実施 |
| T19-02 | 補助金・助成金の記録と収益認識・圧縮記帳の判断（6.28） | 未着手 | — | 補助金の予定がないため後回し。発生したらContract＋Decisionで記録し、圧縮記帳は交付要綱と一次資料で裏取りして実装 | 後回し |
| T19-03 | 法人化・事業承継・事業譲渡の承継イベントと開始残高の系譜（6.29） | 一部 | 個人と法人を課税期間で切り替える経路を拒否する検証（TaxpayerTypeChanged、6.29.1） | 承継イベント・開始残高の系譜は法人化が現実味を帯びてから。法人化は新しい納税者・帳簿として扱う | 本体は後回し |
| T19-04 | 関係当事者の登録・取引・私的利用の按分・集計（6.29） | 未着手 | — | 法人・監査の論点のため後回し。私的利用の按分は既存の費用配賦（6.24）で足りる | 後回し |
| T19-05 | 源泉徴収の記録・納付・消込と期限連携（6.30） | 未着手 | — | 報酬支払いが発生してから。消込と期限は既存Clearing＋Deadlineで大半を覆えるため、発生時に薄く足す | 後回し |
| T19-06 | 申告の記録と訂正申告・更正・帳簿との差異の記録（6.30） | 一部 | TaxReturn集約（申告記録・帳簿との差異と合計・訂正申告と更正は元の申告参照と理由必須WH3・差異は帳簿訂正と別記録WH4・税目は選択肢WH5・期間と報告は記録したものだけWH6・取下げWH7）・イベント・Book統合・Codec・テスト。申告・訂正・取下げの記録と一覧のCLI | 帳簿との差異の入力と表示、申告期限との連携 | 薄く実施 |
| T19-07 | エージェント主体の登録・起票と承認の分担・失効（6.31） | 一部 | AgentActor集約（登録・許可範囲・有効期限・停止・失効、起票は下書きのまま確定しないAG1、範囲外・失効後・期限切れの拒否AG2、承認者は人間のActorIdの型のみAG3、起票者と承認者の組の表示）・イベント・Book統合・Codec・テスト | 画面・CLI入口、Membership失効との連動、組織方針で本人確認済み承認を必須にする設定 | 薄く実施 |
| T19-08 | 承継アクセスの方針と鍵の承継（6.31） | 未着手 | — | 鍵の分割保管・預託の仕組みはセキュリティ設計として重く、拙速に作らない。リカバリーコードとRecoverOwnerで当面足りる。方針記録と未設定警告から後段で | 後回し |

## Phase 20：ロイヤリティの変動対価・決算期変更/廃業/清算・継続企業の評価記録（一部）

薄く実施する範囲に絞った（2026-12-20 精査）。収益・法人化・廃業という発生していない事実への先回りになる判断・処理は後回しとし、記録の型だけを先に置く。発生した時点で一次資料で裏取りして作る。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T20-01 | ロイヤリティの変動対価の見積り・制約・報告照合（6.28） | 一部 | Royalty集約（見積りの追記のみの履歴PD5・期待値／最頻値・制約後の金額と根拠の必須・制約が見積額を超える場合の拒否・報告額と制約後見積額の差異照合）・イベント・Book統合・Codec・テスト | 収益認識の仕訳生成・契約台帳の報告期限との連携・画面／CLI入口は、収益が発生し適用基準を一次資料で裏取りしてから | 薄く実施 |
| T20-02 | 決算期変更・短縮事業年度、廃業・清算（6.29） | 一部 | EntityLifecycle集約（決算期変更の記録は既存の事業年度への参照と理由が必須LC5、短縮事業年度自体はPeriodの重なり・連続性検証で作成、廃業・解散・清算結了の記録と順序検証）・イベント・Book統合・Codec・テスト | 廃業・清算に伴う申告・保存義務の手続き連携（LC6はPreservationが継続評価）、比較期間の長さの表示、画面／CLI入口は発生時に | 薄く実施 |
| T20-03 | 継続企業の前提の評価記録（6.29） | 一部 | EntityLifecycle集約（結論・根拠・対応策・評価者・対象期間の記録、重要な不確実性がある場合は対応策必須、最新結論の導出）・イベント・Book統合・Codec・テスト | 法定開示の判定ではなく自己評価の記録。報告版への紐付けと開示文の生成は法人化・監査の時点で一次資料で裏取りしてから | 薄く実施 |

## Phase 21：探索・類似検索 shittaka（一部）

要件定義 8.31・DEC-041。法定検索とは併存させ、置き換えない。P0 より先に完成させる対象にはしない。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T21-01 | 要件定義（8.31）と DEC-041、NFR-SEC-011 の例外範囲の明示、未決事項の決定 | 完了 | `docs/requirements/08-functional/31-exploratory-search.md`（8.31.6 の決定・8.31.7 の受容）・`29-decisions.md`、設計書 9.9.1・9.13 | — | — |
| T21-02 | `crates/shittaka`：Qdrant Edge 0.9.0 の揮発性の索引（BM25・鍵付きハッシュ・起動時の掃除）と IPC | 一部 | `crates/shittaka/src/{index,ipc}.rs`・`ipc/wire.rs`・`main.rs`、`tests/{index,ipc}.rs`、`proto/owl/search/v1/`、`ci/cargo_audit.py`（勧告の例外。期限 2027-06-30） | Linux・macOS の CI でのビルドとテスト、release ビルドの時間とサイズの計測 | — |
| T21-03 | Haskell 側の射影（Query 層の純粋関数）と候補の照合 | 完了 | `Query.ExploratorySearch`、`test/Query/ExploratorySearchSpec.hs` | — | — |
| T21-04 | shittaka の起動・IPC（Infrastructure） | 完了 | `Infrastructure.Shittaka`・`Infrastructure.Ipc.Search`、`test/Infrastructure/{ShittakaSpec,Ipc/SearchSpec}.hs` | — | — |
| T21-05 | 探索検索のコマンド・画面（Interface）と鮮度・近似の表示、画面での索引の準備と進捗（FR-SRH-013） | 一部 | `owl explore`（`Interface.Controller.Search.Explore`・`Interface.Presenter.Search.Explore`・`messages/search/explore/`）、TUI の探索検索の画面（`/`。対象範囲・スコア意味の明示、候補選択と仕訳帳/証憑確認への詳細遷移、Ctrl+S検索）、`Seal`・`Progress`・`Ready`（`search.proto`）、`test/Interface/TuiSpec.hs` | 実索引での遷移の目視確認 | — |
| T21-06 | 類似に基づく候補の提示（要件 8.32：似た仕訳・重複の疑い・逸脱・分類・契約） | 未着手 | — | 用途ごとの射影の拡張と読み取りモデル（`*Explanation`） | 要件定義は `docs/requirements/08-functional/32-similarity-suggestions.md` |

## Phase 22：制作台帳（リソース管理）（一部）

要件定義 8.33・DEC-042。制作管理をタスク管理ではなくリソース管理として扱い、実体・ブレイクダウン・状態・見積対実績の 4 要件を会計を核として再定義する。判断系譜モジュール（シグナル・決めごと）は P3。実装は段階ゲート（運用実験、実物の増加、支出説明の必要）の後に行う。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T22-01 | 要件定義（8.33）と DEC-042、設計書 6.32 | 完了 | `docs/requirements/08-functional/33-production-ledger.md`・`29-decisions.md`、`docs/design/06-domain/32-production-ledger.md` | — | — |
| T22-02 | 運用実験：道具なしの時間記録の継続、ブレイクダウン自動抽出の一致率、原価が意思決定を変えた事例の記録（FR-PLG-014） | 未着手 | — | 実験の実施と指標の記録。前提が崩れたら要件を見直す | — |
| T22-03 | コア実体・ブレイクダウン・状態・見積対実績（6.32） | 未着手 | — | 段階ゲートの後に実装 | 設計のみ |
| T22-04 | 判断系譜モジュール（シグナル・決めごと、P3） | 未着手 | — | コアの後に実装 | 設計のみ |

## Phase 23：複数会計基準対応（日本基準・IFRS 等の出し分け）（一部）

設計書 6.33。仕訳は事実として一本に保ち、決算書を出すときに基準プロファイルで読み分ける。税務は財務報告の基準とは別の読み方として分け、準拠は主張しない（DEC-012）。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T23-01 | 設計（基準プロファイル・論点レジストリ・網羅性評価・判断と見積り・遡及修正・開示・内部統制・基準改訂への追随・税務との分離・連結と単体の区別、6.33） | 完了 | `docs/design/06-domain/33-accounting-standards.md` | — | 一次資料で確認した範囲と未設定事項を明記 |
| T23-02 | ドメイン層（StandardProfile・TopicRule・InterpretationRun・StandardAdjustment・TopicOutcome）と代表論点の数値化（のれん償却の戻し、開発支出の資産計上、特別損益と表示の組替え）。開発支出の要件を満たしたことの判断記録との接続を含む | 未着手 | — | 実装とテスト。不変条件 GS1〜GS5・GS7、論点の依存と循環の拒否を含む | 6.33.14 第 1 段階。先に T10-20 |
| T23-03 | 決算書画面（対象年度の選択、基準の選択、実行、網羅性評価の要約、調整表、二基準の比較）、取引の詳細からの基準の切替えと出力ウィザードへの接続 | 未着手 | — | TUI 実装とスクリーンショット確認 | 6.33.13 |
| T23-04 | 残りの論点の判断記録・見積り記録・重要性評価との接続、開示チェックリスト、比較情報と遡及処理 | 未着手 | — | 実装とテスト。期首の一致（GS6）を含む | 6.33.14 第 2 段階、6.7・6.17.4 |
| T23-05 | 事実の追加捕捉が必要な論点（減損、税効果等）と契約台帳との接続 | 未着手 | — | 実装とテスト。適用時期による規則の切り替えを含む | 6.33.14 第 3 段階、T18-01、T25-02 |
| T23-06 | 基準改訂への追随の仕組み（ASBJ・IASB・金融庁の公表の確認、影響評価、プロファイル版の更新と回帰テスト） | 未着手 | — | 運用手順と実装 | 6.33.10。リース新基準と IFRS 18 の適用開始が近い |
| T23-07 | 連結対応（グループ構成、支配の判定、連結調整、非支配株主持分、持分法） | 未着手 | — | 設計の詳細化と実装 | 6.33.12。単体対応とは分ける |
| T23-08 | 税務プロファイル（別表調整）と税効果会計との接続 | 未着手 | — | 設計の詳細化と実装 | 6.33.11。財務報告の基準選択とは入口を分ける |
| T23-09 | 借手のリース・段階 1：リースかどうか・期間・割引率の判断の記録、使用権資産とリース負債の導出、短期・少額、仕訳の下書き、読み分けの調整、照会（FR-LSE-001〜007） | 未着手 | — | 実装とテスト。LS1〜LS4・LS6〜LS8 | 設計（6.35、DEC-046。一次資料を 2026-12-25 に確認）。6.35.9。T23-02 の後 |
| T23-10 | 借手のリース・段階 2：条件の変更と見直し、見直しの案内、移行、注記の資料（FR-LSE-008〜011） | 未着手 | — | 実装とテスト。LS5 | 設計（6.35）。6.35.9。T23-09・T23-04 の後 |

## Phase 24：データ保存・暗号・永続化の設計課題（完了）

設計書 9.17。基本原則は論理オブジェクトの不変性と物理ストレージの可変性の分離。何年後でも正しく検証できることを保存基盤の責務とする。課題の定義は記録済みで、実装は各課題の優先順位に従って後段で行う。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T24-01 | データ形式仕様と暗号学的検証の厳密化（9.17.1） | 完了 | `docs/data-format.md` と照合例（`docs/data-format/`：署名・暗号化・抹消・統合・Attestation・Manifest・鍵の包装・復旧パッケージ、全イベントの例と型の一覧）。知らない欄・足りない欄・重複した欄・未対応の版を拒否（`FormatSpec`） | — | P0 |
| T24-02 | Manifest のクラッシュ整合性とロールバック耐性（9.17.2） | 完了 | 書込の状態と中断時の扱い（9.5.1・9.5.3）、控えを OS の資格情報ストアに置く巻き戻しの検出と、他の端末が持つ自端末の Manifest による検出（9.4.3）。各段階で止めるテスト（`ManifestSpec`）と、構成員どうしのテスト（`MembersSpec`） | — | P0。OS ごと巻き戻され、他の端末もない場合は検出できない |
| T24-03 | 暗号鍵・nonce・暗号方式の安全性（9.17.3） | 完了 | 乱数と nonce の規則（9.8.6）、鍵のライフサイクル（9.8.7）。登録した鍵を別の値で置き換えない（CR6、`KeyStoreSpec`）。nonce を渡す口を作らず、暗号の部品と乱数源の使い手を限る検査（`LayerSpec`・`CryptoSpec`） | — | P0。復旧コードの変更は未対応 |
| T24-04 | 論理オブジェクトと物理ストレージの分離（9.17.4） | 完了 | Pack（9.5.4）：`Store.Pack`。バイト列を変えずにまとめ、読み戻して確かめてからばらのファイルを消す。読込・同期・バックアップ・値の抹消が Pack を扱う。中断・破損・並行した読込のテスト（`PackSpec`） | — | P1。帳簿を開く時間の短縮（12.4） |
| T24-05 | メタデータ漏洩と圧縮への対策（9.17.5） | 完了 | 鍵なしで見えるものの評価と実測（9.17.5）。圧縮・padding は採用しない。見直す条件を記録 | — | P1 |
| T24-06 | 永続化性能と耐久性の両立（9.17.6） | 完了 | 同期の回数と時間の実測（9.17.6）。Strong durability を続け、バッチ化は採用しない。見直す条件を記録 | — | P2 |
| T24-07 | バージョニングと長期互換性（9.17.7） | 完了 | 5 種の版の独立管理。知らない種類・版・方式・欄は更新を案内して拒否。保存形式は固定したバイト列の例と比べる（`FormatSpec`） | — | P1。開発段階なので古い版からの変換は作らない（最初の公開の時点の形式を基準にする） |

## Phase 25：契約条件の予定表（貸付・借入の返済、前払・前受）（一部）

要件定義 8.34・DEC-044、設計書 6.34。経理が表計算ソフトで別に管理している返済予定や期間配分を、契約・証憑・仕訳とつないで扱う。予定表は条件から導出し、保存しない。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T25-01 | 要件定義（8.34）と DEC-044、設計書 6.34 | 完了 | `docs/requirements/08-functional/34-contract-schedules.md`・`29-decisions.md`、`docs/design/06-domain/34-contract-schedule.md` | — | — |
| T25-02 | 貸付・借入の条件、予定表の導出、条件の変更と繰上返済、照会 | 一部 | `Domain.Contract.Schedule`（予定表の計算と PS1〜PS4）、`Domain.Contract` と `AgreeTerms`・`AmendTerms`・`RecordPrepayment`（契約への記録。利息の約束は契約ごとの条件、DEC-045）、`owl contract terms`・`amend`・`prepay` と拒否の説明、`Query.ScheduleView` と `owl schedule`・`show`・CSV | 利息の約束を実際の返済予定表と突き合わせる | 6.34.8 第 1 段階。T18-01、先に T10-20 |
| T25-03 | 実績との対応付け、仕訳の候補、経過利息、期限と資金繰り予測への接続 | 一部 | `Domain.Contract.Settlement`・`SettlementService`、`owl contract settle`・`match`・`unmatch`・`accrue`（PS5・PS6）、充当の順序の規則 `civil-code.payment-allocation`、回ごとの状態（`Query.ScheduleView`、一覧・画面・CSV）、期限の一覧への表示（`owl deadlines`・期限タブ）、資金繰り予測への接続と、契約に結び付けた定期取引の除外（PS8。`owl recurring add --contract`） | 定期取引を期限の一覧に加える（6.34） | 6.34.8 第 2 段階。T18-02 |
| T25-04 | 前払・前受の期間配分 | 完了 | `Domain.Contract.Apportionment`（PS7）、`owl contract apportion`・`end-apportionment`・`retract-apportionment`、`Query.ApportionmentView` と `owl schedule apportionments`・`apportionment`・CSV | — | 6.34.8 第 3 段階 |
| T25-05 | 相手方の予定表との照合、途中からの登録、出力 | 完了 | 途中からの登録（`--carried-in`）、CSV（`owl schedule show --csv`）、`Domain.Contract.CounterpartySchedule`（PS9）、`owl contract state-schedule`・`withdraw-schedule`、`owl schedule show --compare` | — | 6.34.8 第 4 段階 |
| T25-06 | 契約の画面の予定表のタブ、取引先・題名からの検索 | 一部 | 契約台帳から開く返済の予定の画面（`s`。理由・変更・もとになった記録）、`owl schedule show <題名・取引先の一部>`・`owl schedule --counterparty` | 画面のテスト（80×24・120×40）、実際の端末での表示の確認 | 6.34.7 |
| T25-07 | 対象の拡張（割賦、敷金・保証金、納付予定、分割入金） | 未着手 | — | 設計の詳細化と実装 | P2。FR-SCH-010。リース料は T23-09 |

## Phase 26：活動のフィード（誰が何をしたか）（一部）

要件定義 FR-HIS-006・007・DEC-047、設計書 6.14.5・11.7.6。既存の記録から導出する表示で、ドメインは変えない。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T26-01 | 要件定義（FR-HIS-006・007）と DEC-047、設計書 6.14.5・11.7.6 | 完了 | `docs/requirements/14-history.md`・`29-decisions.md`、`docs/design/06-domain/14-history.md`・`11-cli.md` | — | — |
| T26-02 | 読み取りモデル：1 Tx を 1 件にまとめ、主な出来事を選ぶ。絞り込み | 未着手 | — | `Query.FeedView` とテスト（FD1〜FD5）、10,000 件のベンチ | 6.14.5。`Query.Log` の並びと理由を使う |
| T26-03 | `owl feed` と日英の文 | 未着手 | — | 文言・Presenter・CLI とテスト | T26-02 の後 |
| T26-04 | フィードの画面、説明の画面への移動 | 未着手 | — | 画面とテスト（80×24・120×40） | 11.7.6。T26-03 の後 |
| T26-05 | 前回から増えた分（端末ごとの確認済みの位置） | 未着手 | — | 保存と読込、FD6、2 台の同期で後から届いた記録のテスト | FR-HIS-007。T26-03 の後 |

## Phase 27：表と系譜の閲覧（visual）（一部）

要件定義 8.36・DEC-048、設計書第16章。CLI の表を既定とし、明示したときだけ同じ端末のブラウザで読む読み取り専用の表示を開く。eyrie を使う応用に共通する土台は `eyrie-view`（eyrie設計書10章）に置く。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T27-01 | 要件定義（8.36）と DEC-048、設計書第16章、eyrie の閲覧の土台の設計（FR-EYR-134〜141、eyrie設計書10章） | 完了 | `docs/requirements/08-functional/36-visual.md`・`29-decisions.md`、`docs/design/16-visual.md`、`packages/eyrie/docs/requirements.md`・`packages/eyrie/docs/design/10-viewer.md` | — | 実装は未着手。P2 |
| T27-02 | `eyrie-view`：表示の辞書、記録・現在の状態・履歴の表、系譜、導出位置、分類と秘匿 | 未着手 | — | 実装とテスト。OWL以外の小さな応用での確認 | eyrie の載せ替え（E9）の後 |
| T27-03 | OWL の表の宣言と `owl view` の CLI の表 | 未着手 | — | 読み取りモデル、文言、CLI とテスト | T27-02 の後 |
| T27-04 | 同じ端末のブラウザ表示：待ち受け、認証、宛先と出所の検査、内容防御、Svelte の静的な画面部品 | 未着手 | — | 実装とセキュリティのテスト、依存の検査 | T27-03 の後。証憑の原本と書き出しは含めない |
| T27-05 | 大きな帳簿での測定、画面の目視確認、利用者向けの説明 | 未着手 | — | 10万件級の測定、80×24・120×40 などの画面確認、`docs/security.md` への限界の明記 | AC-116〜121 |

## Phase 28：保存の eyrie への載せ替えと初期リリースの約束（一部）

eyrie設計書8章・9章・11章、DEC-049・050。`docs/known-issues.md` の穴は、「関連・備考」の「既知の問題」から辿る。記録のある帳簿は、作成・記録・同期・検査・バックアップ・復元まで記録の経路で動く。記録のない古い帳簿は今の保存で開くため、古い保存はまだ消せない。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T28-01 | 識別子の導出と、`step` の残り | 一部 | 宣言の欄・最終利用日・保存義務を記録と照合。基準値を検証できない配賦の下書きは転記キーが正しくても拒否（8.4節） | 取込・証憑・資産・制作費・申告などの識別子 | eyrie設計書 8.4・9.1 |
| T28-02 | 保存の置き換え（`Application`・`Custody`・`OpenBook`） | 一部 | 器・作成・記録の切り替え。承認と所有の証明、サインイン、招待による参加、最初の利用者登録、復旧と鍵の更新の連名・同じ記録化。仮想帳簿を正本とは別の記録にした（記録の名前は仮想帳簿の識別子）。検査・バックアップ・復元を記録に切り替えた（目録は形式 3、要約は作った端末の署名）。端末の参加で記録の鍵を封筒で渡す。原本を封じる鍵を版ごとの記録の鍵から導く。端末の間の記録のやり取り（挨拶・応答・受信・始末、登録が写しにない端末の挨拶と登録を含む記録の受け取り）、順番をずらした統合、鍵待ちの間は古い鍵で書かないこと。競合の一覧と解決（承認必須ではパスキー連名、任意では許し、鍵待ちでは断る）、証言による同期の件数、矛盾する証言と巻き戻しの注意。盗難端末の攻撃（並行する失効と役割低下、失効の前後で届く盗まれた鍵、互いの失効の後の復旧、使用済みの復旧コード、パスキーなしの利用者登録）を記録の経路で防ぐこと。取得の途中の原本の写しは専用の場所に置き、次に開いたときに消す。所在の記録がない写しは検査で示す。値の抹消の宣言と署名した別記録による削除、締めの本文の`CHK-PRS-05`の照合。旧形式でも転記時の貸借と期間を検査。復旧コードを使った端末登録と交代、登録直後の同期、原本の転送、統合の履歴を2台・10台で確認 | 古い保存の削除 | FR-SYN-005・T9-05 |
| T28-03 | 同期と応答：hushway の伝文、失効した相手への応答と接続の切断 | 完了 | 失効した相手に渡さない応答（eyrie の `respond`・`serves`、eyrie設計書 11.5）。登録が写しにない端末の挨拶と、登録を含む記録の受け取り。hushway の伝文と挨拶の受け渡し、要求への相手付け、失効した相手への一覧・告知・原本・伝文の拒否と接続の切断、受け取り側の注意の蓄積と表示、統合の待ち（2 秒と順番ごとに 0.5 秒）、伝文の上限が包む分を入れても 16MiB に収まること | — | 既知の問題：受信1件ごとに読み直す |
| T28-04 | 鍵・復旧・招待：鍵の名前、復旧用の封筒の同期、Owner の不在からの復旧、招待の取消 | 完了 | Owner の不在からの復旧の規則（`Domain.Authority`・`Step.Restoration`、eyrie設計書 11.2）。復旧・失効での招待の取消と、復旧コードでのパスキーの追加の規則（`Authority.Recorded`・`Step.Personnel`、11.9）。復旧と鍵の更新・失効の製品経路（復旧・初期化・鍵の更新は同じ記録、`OwnerRecovered` は署名した復旧鍵の検証鍵を持ち、判断が使った主体の鍵と照合する。新しい復旧コードの確認まで）。招待一覧で権限の失効を表示し、端末失効後は残る未使用の招待と取り消し方法を案内する。鍵不足で開けない場合・全検査・一部だけ読める場合（status、doctor）に不足鍵の名前を示す。封筒が後から届くと解消する。復旧・鍵更新は記録の鍵と封筒を使用し、新しい復旧コードで再度開ける。端末失効後の招待の可否を複数端末で検証。並行復旧の自端末での選択を保存し、受信・再オープン・選び直しで再判定。選択の食い違いを表示。並行復旧の一覧と選び直し、招待時の署名付きの選択の受け渡し（8.7節） | — | FR-EYR-132・ExchangeSpec・MembershipSpec |
| T28-05 | 登録と承認：登録にパスキーか復旧コード、裏書きの範囲、承認を必須にする切替との並行 | 完了 | 裏書きに数えるものと、解決の権限（`Domain.Authority.Endorsement`・eyrie、eyrie設計書 11.3）。承認を省いた記録が許しに頼ることを残す規則と、承認の一覧への報告書の承認・交付と納税者の属性の追加（`Step.Entitlement`・`operationsOf`、11.4）。承認と所有の証明を、計画した記録へのパスキーの連名にした（`Prepared` が計画を持ち、チャレンジは eyrie の署名文の SHA-256）。復旧コードでの登録の経路（`runRecoveryUseCase`）。招待による参加とサインインの連名、最初の利用者登録の画面の手順（復旧コードで登録と最初のパスキーを同じ記録に書き、新しいコードを控え直す）。利用者・端末の登録と端末の役割変更に記録を必須とし、参加の応答は自端末宛ての記録の鍵をすべて確認してから確定。参加後、登録が届くまでバックアップを拒否。同期の認証と受信は記録の構成員と伝文に一本化。参加時の署名付き一覧は自端末の登録が届くまでの認証だけに使う | — | DEC-050・FR-ACT-005 |
| T28-06 | 失効の画面と見直しの一覧：端末・利用者の警告、最後に信頼できる時点 | 完了 | 失効のときに、その端末が書いた記録と、その端末が登録した端末・利用者、競合する使用のため採用されていない主体のうち、その端末が登録したものとその端末が使ったものを一覧で並べる（FR-EYR-133。ほかの端末の競合は混ぜない）。`--trusted-until`で最後に信頼できる時点を指定すると、その記録と祖先を見直しから外し、指定した時点は失効の記録に残る。後で指定なしに見直しても、残した時点を使う。利用者を引退させたときは、その利用者として書いた記録のある現役の端末を警告として並べる | — | 既知の問題：盗難後・失効前の記録、利用者を外しても残る端末 |
| T28-07 | 捨てた後の証言、評価の置き換えと訂正の確定、抹消の漏れ | 完了 | 捨てた後の証言（`Eyrie.Testify`・`Eyrie.Shed`、eyrie設計書 11.6）。訂正の確定で評価を確かめ直す規則（`Domain.Decision.Confirmation`、11.7）。待機・隔離に残る値の抹消と、値を除けない記録を渡さないこと（`Eyrie.Lingering`・`Eyrie.Offer`、11.8）。原本の抹消と所在ごとの削除確認の付帯物、分岐解決後の表示。宣言前の復元から保存義務を登録し、両方の解決を3台で検証。評価の置換後に記録を開き直して古い訂正確定を拒否（11.7・11.8） | — | eyrie と `Domain.Decision` |
| T28-08 | 呼び手の義務の試験と、10 万件の比較 | 一部 | 最大の記録が入らない応答の上限を作れない型（`ParcelLimit`、eyrie設計書 11.10）。義務の試験：記録の後の`pack`（忘れる変異で落ちることを確認）、やり取りの後の`shed`（上限64MiBは仮。ふつうの記録で約5万件分）と`attest`・控え、統合の待ち、伝文の上限。10万件の計測と旧版の実測値との比較。基準状態と招待元の表を正格化し、10万件の再オープン後の生存量を測定。主体の直接抽出と付随情報の欄別照合後は9.060秒、566 MiB、再オープン単独の割り当て24.56 GiB（12.4）。全検査は写しを使わず、読めない記録を検出。バックアップ対象をFR-EYR-124に限定 | 開く時間とメモリの目標未達。旧版との同条件比較と`shed`上限の見直し | 12.4・U-05・U-10・U-11。既知の問題：件数の多い帳簿のメモリ |
| T28-09 | 消費税の記録項目と、事業をしていない個人 | 完了 | 事業をしていない個人（設計書 6.18.4）。明細の消費税の未確認の表し方、相手方の登録番号と確認日、後からの確認 `owl tax confirm`（設計書 6.16.7） | — | FR-JNL-015・FR-TXP-006・AC-122・123。区分・税率・税込・税額は明細にある |
| T28-10 | 所在が一つだけの原本の表示と、最小の申告記録 | 完了 | 最小の申告記録（税目・種類・課税期間・提出日・基礎にした報告の記録と一覧、誤った記録の取下げ、申告済みの期間の締めの再開の警告。`owl tax return`・`owl tax returns`・`owl period reopen --already-filed`。6.30）。所在が一つだけの原本の件数と手動複製の手順を `owl status`・`owl check` に表示。2 か所目の走査後の非表示を英日で確認 | — | FR-STG-008・FR-AMD-004・AC-124・125。申告の記録の一部は T19 の課題で実装済み |
| T28-11 | 試験的な機能の表示 | 一部 | CLI の使い方と入力エラーに日英の表示を追加。探索検索、定期取引、期首の取崩しの見出しに表示 | 残る画面・混在する選択肢・説明の確認 | DEC-049 |
| T28-12 | 受ける側・置く側の上限と、1 件ごとの全件の読み直し | 一部 | 受信した伝文を取り込む前に送信側と同じ上限を適用 | 検疫・告知・付帯物・封筒の上限。復旧用の封筒を押し出さない。費用が履歴の長さに比例しないこと | 載せ替えの後。eyrie設計書 11.1 |
| T28-13 | 検査器の対象を、除外の一覧つきの全走査に改める | 完了 | packages 配下の全パッケージ・ベンチ・例を走査し、規則別の除外を明記。推移的な import と循環を検査し、説明の起点の解決を分離。Place の構成子とレコード更新を非公開にした | — | ci/test_style.py・LayerSpec・StoreSpec |
