# 6.32. ProductionLedger（制作台帳・リソース管理）

長期間の制作における制作管理を、タスク管理ではなくリソース管理として扱う設計。要件は 8.33（FR-PLG-*）。既存の制作トラッキング（Flow Production Tracking、ftrack、Kitsu、AYON）が備える実体・ブレイクダウン・状態・見積対実績の 4 要件を、会計を核として再定義する。レビュー画面と DCC 連携は対象外。優先度は P2、判断系譜モジュールは P3。実装は段階ゲート（8.33 FR-PLG-014）の後に行い、本節は継ぎ目の設計を定める。

## 6.32.1. 置き場所

- 制作台帳は会計台帳とは別のイベント列として持ち、取引・契約・期限・証憑への参照で結ぶ。会計の正本（Canonical Store の Tx DAG）を制作管理の都合で汚さない。
- 制作プロジェクトは 6.28 の `ProductionProject` を再利用する。分析軸（6.24）とは分ける。
- 原価の積み上げは管理会計（6.24、DEC-034）の範囲に置き、財務会計の正本の金額・確定報告・税務の判定を変えない。資産計上の判断は Decision（6.7）として記録する（DEC-038）。
- 主体は Actor（6.25）を再利用する。人間、AI／エージェント、外注先を同じ型で扱い、エージェントの起票と人間の確定の分担は DEC-039 に従う。
- 同期・暗号化・Membership は既存基盤を再利用する。制作台帳のイベント列も署名・暗号化の対象とし、平文を Gossip に流さない。

## 6.32.2. 型（案）

```haskell
data Sequence = Sequence
  { sequenceId :: Id 'KSequence
  , sequenceProject :: Id 'KProductionProject
  , sequenceTitle :: Text
  }

data Shot = Shot
  { shotId :: Id 'KShot
  , shotSequence :: Id 'KSequence
  , shotCode :: Text            -- 命名規則はプロジェクト設定
  , shotRuntime :: Maybe Duration
  }

data ProductionAsset = ProductionAsset
  { assetId :: Id 'KProductionAsset
  , assetProject :: Id 'KProductionProject
  , assetKind :: Text           -- 種別はプロジェクト設定で定義する
  , assetCode :: Text
  }

data AssetVersion = AssetVersion
  { versionAsset :: Id 'KProductionAsset
  , versionNumber :: Natural
  , versionContentHash :: ContentHash
  , versionSource :: VersionSource  -- 自動抽出 / 手入力の区別
  }

-- ブレイクダウン：ショットが必要とするアセット（部品表）
data BreakdownEntry = BreakdownEntry
  { breakdownShot :: Id 'KShot
  , breakdownAsset :: Id 'KProductionAsset
  , breakdownSource :: BreakdownSource  -- 参照関係からの自動抽出 / 人の確認 / 手入力
  }

-- タスクは派生実体。保存するのは状態遷移のイベントだけ
data ProcessStep = ProcessStep  -- 工程の定義はプロジェクト設定
  { stepName :: Text
  , stepOrder :: Natural
  }

data WorkEvent
  = StepStarted WorkTarget ProcessStep ActorId Timestamp
  | StepSubmitted WorkTarget ProcessStep ActorId Timestamp
  | StepApproved WorkTarget ProcessStep ActorId Timestamp
  | GateFrozen GateId ActorId Timestamp
  | GateThawed GateId Reason ImpactEstimate ActorId Timestamp
  | TimeRecorded WorkTarget ActorId Duration TimeSource
  | ComputeRecorded WorkTarget Duration ComputeSource

data WorkTarget
  = ShotTarget (Id 'KShot)
  | AssetTarget (Id 'KProductionAsset)

-- 判断系譜モジュール（任意、P3）
data Signal = Signal
  { signalId :: Id 'KSignal
  , signalRawContent :: Text        -- 原文。解釈は推定として分ける
  , signalSource :: SignalSource    -- 出所（捕捉した主体、経路、送信者）
  , signalCapturedAt :: Timestamp
  , signalTriageBy :: Timestamp     -- 判断期限。実行期限ではない
  , signalExpiresAt :: Timestamp
  , signalDisposition :: Maybe Disposition  -- 決めごと化 / 資料化 / 見送り / 失効
  }

data ProductionDecision = ProductionDecision
  { decisionId :: Id 'KProductionDecision
  , decisionState :: Confirmed | Proposed | Undecided
  , decisionScope :: DecisionScope  -- 対象範囲（部・シーケンス・ショット等）
  , decisionReason :: Maybe Reason  -- 確定には必須
  , decisionOrigin :: Maybe (Id 'KSignal)  -- 系譜
  }
```

## 6.32.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| PL1 | タスク・成熟度・原価は保存せず、実体とイベントから導出する。導出結果を正本にしない（DEC-029） |
| PL2 | 状態遷移はイベントとしてのみ記録し、過去のイベントを書き換えない。訂正は新しいイベントで行う |
| PL3 | 解凍イベントは理由と、提示した変更影響（下流ショット数・推定再作業時間とその根拠）を持つ |
| PL4 | 原価の積み上げは、支出分については経済的事実・仕訳明細への参照を持ち、参照先の金額と一致する。時間・計算分は単価・換算率の仮定を明示する |
| PL5 | 時間・計算の実績の欠落期間は欠落として表示し、補間した値を実績として扱わない |
| PL6 | 確定した決めごとは理由を持つ。シグナルから決めごとへの変換は系譜として辿れる |
| PL7 | シグナルは担当・優先順位・実行期限を持たない。出口は決めごと化・資料化・見送り・失効のいずれかである |
| PL8 | プロジェクト設定の変更はイベントとして記録し、変更前後の値と変更した主体を辿れる。マシン設定は台帳に記録せず同期もしない |
| PL9 | 判断系譜モジュールを無効にしても、コア実体・ブレイクダウン・状態・見積対実績の導出が変わらない |

## 6.32.4. 設定の設計

設定は 3 層に分ける（FR-PLG-013）。

- マシン設定：プロジェクトフォルダの場所、DCC ツールのパス、レンダーキューの接続先、キャッシュ置き場。端末ごとの値とし、帳簿に記録せず同期もしない（利用者設定の扱い、CLAUDE.md 3 章に倣う）。読めなければ知らせてから既定値を使う。
- プロジェクト設定：工程の定義と順序、状態と凍結ゲートの定義、命名規則、時間の粒度、単価と通貨、計算コストの換算率、見積の既定値、シグナルの判断期限と失効の既定値、任意モジュールの有効・無効。台帳と一緒に持ち運べるデータとし、エクスポートとインポートができる。プリセットとの差分だけを保存する。変更はイベントとして記録する（PL8）。
- ユーザー設定：言語、表示、通知。既定値の連鎖を持つ。

特定の制作主体・作品・機械に固有の値を、コードや既定値に焼き込まない。既定値はプリセットとして与え、設定しなくても動作する。

## 6.32.5. 既存集約との関係

- ProductionProject（6.28）：制作プロジェクトの正本。制作費の集計（FR-PDC-002）と資産計上の判断（FR-PDC-003）へ、原価の積み上げを入力として渡す。
- Fact（6.5）・Ledger（6.8）：支出は経済的事実・仕訳明細への参照で結び、転記を発生させない。
- Contract（6.26）・Deadline（6.27）：調達・権利の契約と、納品・応募・報告の期限を参照する。
- Management（6.24）：原価の積み上げと見積対実績は管理会計の読み取りモデルとして構築し、元帳と一致させる。未割当を明示する。
- Actor（6.25）：作業・判断・設定変更の主体。エージェント主体は DEC-039 に従う。
- Evidence（6.3）：支出と契約の証憑への参照。判断系譜の終端は証憑まで辿れる。

## 6.32.6. 照会（読み取りモデル）

- 資源の配分：プロジェクト・シーケンス・ショット・アセットごとの時間・計算・支出の見積対実績と原価。根拠（構成要素、参照先、仮定）を含む。
- 準備判定と再利用：ショットごとの素材の揃い、アセットごとの再利用回数。
- 変更影響：変更・解凍で影響を受ける下流ショットと推定再作業時間（根拠と幅を含む）。
- 判断系譜：シグナルから決めごと、シーン、支出、証憑までの鎖。モジュール無効時は表示しない。
- 欠落の明示：時間記録の欠落期間、参照切れのアセット、根拠を辿れない原価は不足として明示する。

## 6.32.7. テスト観点

- PL1〜PL9 の不変条件。特に、タスク・成熟度・原価がイベント列から再導出できること、解凍イベントが理由と影響提示なしに記録できないこと。
- ブレイクダウンの自動抽出が手入力の確認で上書きされても、抽出元と確認の履歴が残ること。
- 単価・換算率の変更で原価の導出が変わっても、過去の確定報告と資産計上の判断が変わらないこと。
- 判断系譜モジュールの有効・無効でコアの導出が変わらないこと（PL9）。
- プロジェクト設定をエクスポートして別の機械でインポートし、同じ導出結果になること。マシン設定が台帳に混入しないこと。
- 段階ゲートの検証（FR-PLG-014）：運用実験の指標（時間記録の継続、自動抽出の一致率、原価が意思決定を変えた事例）を記録し、前提が崩れたら要件を見直す。
