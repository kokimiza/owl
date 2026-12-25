-- | 資金繰り予測の答え：予測・モデルごとの検証・前提と警告
module Query.ManagementView.ForecastReport
    ( ModelKind (..)
    , ForecastReportWarning (..)
    , DetailKind (..)
    , ForecastBandRow (..)
    , CounterpartyEffect (..)
    , PlannedRow (..)
    , EstimateRow (..)
    , ModelReport (..)
    , ForecastReport (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Word (Word64)

import Domain.Management.Tags (PeriodKey)
import Query.Forecast (DueBasis, EstimateScope, SettlementSegment (..))


-- 資金繰り予測 ----------------------------------------------------------------

data ModelKind = SurvivalModel | HierarchicalModel | BstsModel
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ForecastReportWarning
    = -- | 決済済みの学習データが不足している（件数）。
      InsufficientSettledWarning Int
    | -- | 取引先の学習データが少ない（名前・件数）。
      SparseCounterpartyWarning Text Int
    | -- | 取引先の区分の学習データが少ない（区分・件数）。
      SparseSegmentWarning SettlementSegment Int
    | -- | モデルの推定に失敗した。
      ModelFitFailedWarning
    | -- | 科目か部門で絞ったので、定期取引と契約の予定は予測に含めていない。
      ScheduledFlowsExcludedWarning
    | -- | 基準日より前の、記録のない予定（名前・件数）。払ったかどうか分からないので、含めていない。
      PastPlannedWarning Text Int
    | -- | 金額の決まっていない回（名前・件数）。
      AmountUndecidedWarning Text Int
    | -- | 定額の支払いがあるが、定期取引を結び付けていない契約（名前）。
      UnlinkedPaymentWarning Text
    | -- | 条件から予定を計算できない契約（名前）。
      ScheduleUnavailableWarning Text
    | -- | 機能通貨でない契約（名前）。
      OtherCurrencyWarning Text
    | -- | 階層ベイズは検証未実施のため参考表示（既定にしない）。
      HierarchicalReferenceOnlyWarning
    | -- | BSTSの月次系列が短い（件数）。
      BstsInsufficientWarning Int
    | -- | 未消込明細がない。
      NoOpenItemsWarning
    deriving stock (Eq, Show)


-- | 詳細に下げる内部の量（画面の主表示には出さない）。
data DetailKind
    = SigmaDetail
    | DrawsDetail
    | RunsDetail
    | LogLikelihoodDetail
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ForecastBandRow = ForecastBandRow {
    fbrDate :: Day
    , fbrMedian :: Integer
    , fbrLower :: Integer
    -- ^ 80%区間の下限。
    , fbrUpper :: Integer
    -- ^ 80%区間の上限。
    , fbrActual :: Maybe Integer
    -- ^ 同じ尺度で重ねる直近の実績残高（予測行では 'Nothing'）。
    }
    deriving stock (Eq, Show)


data CounterpartyEffect = CounterpartyEffect {
    ceName :: Text
    , ceExpectedDays :: Double
    -- ^ 平均回収日数への翻訳（モデルから導出）。
    , ceDelayProbability :: Double
    -- ^ 30日を超えて遅れる確率への翻訳。
    , ceObservedDays :: Maybe Double
    -- ^ 実績の平均回収日数。
    , ceCount :: Int
    -- ^ 決済済みの件数。
    }
    deriving stock (Eq, Show)


-- | 予測に加えた予定の、出どころごとの件数と合計（入金を正、出金を負）。
data PlannedRow = PlannedRow {
    prName :: Text
    , prCount :: Int
    , prTotal :: Integer
    }
    deriving stock (Eq, Show)


-- | 取引先と向きごとの、決済時期の推定に使った記録。
data EstimateRow = EstimateRow {
    esCounterparty :: Maybe Text
    , esSegment :: SettlementSegment
    , esScope :: EstimateScope
    , esSettled :: Int
    -- ^ 推定に使った決済の件数
    , esUsesCovariates :: Bool
    -- ^ 金額・期日・時期・延滞・分割払いの違いも推定に入れたか
    , esItems :: Int
    , esTotal :: Integer
    }
    deriving stock (Eq, Show)


data ModelReport = ModelReport {
    mrKind :: ModelKind
    , mrTrainingFrom :: Maybe Day
    , mrTrainingTo :: Maybe Day
    , mrTrainingCount :: Int
    , mrBacktestMae :: Maybe Double
    -- ^ バックテストの平均絶対誤差（円）。
    , mrBaselineMae :: Maybe Double
    -- ^ 期日ベース基準の平均絶対誤差（円）。
    , mrCoverage :: Maybe Double
    -- ^ 80%区間の被覆率。
    , mrAdoptable :: Maybe Bool
    -- ^ 採用可否。検証できなければ 'Nothing'（既定にしない）。
    , mrWarnings :: [ForecastReportWarning]
    }
    deriving stock (Eq, Show)


data ForecastReport = ForecastReport {
    frOrigin :: Day
    , frBase :: Maybe Text
    -- ^ 入力にした帳簿の時点（最後の Tx の短縮 ID）。同じ記録・同じ条件なら、同じ結果になる（FR-MGT-014）
    , frHorizonWeeks :: Int
    , frOpeningCash :: Integer
    -- ^ 基準日の現金・預金残高（円）。
    , frProbabilistic :: Bool
    -- ^ 確率的な予測を出せたか（出せなければ期日ベースのみ）。
    , frBands :: [ForecastBandRow]
    , frBaseline :: [(Day, Integer)]
    -- ^ 期日ベースの推計（比較の基準）。
    , frActualCash :: [(Day, Integer)]
    -- ^ 直近の現金残高の実績（週次）。
    , frExpectedCollections :: Integer
    -- ^ 予測期間内の期待回収額（円）。
    , frOpenItemCount :: Int
    , frReceivableTotal :: Integer
    , frPayableTotal :: Integer
    , frPlanned :: [PlannedRow]
    , frEstimates :: [EstimateRow]
    , frAssumedDues :: [(DueBasis, Int, Integer)]
    -- ^ 期日の記録がない明細の、みなした根拠ごとの件数と合計
    , frShortfallProbability :: Maybe Double
    -- ^ 現金残高が下限を割る確率。
    , frFloor :: Integer
    , frRuns :: Int
    , frSeed :: Word64
    -- ^ 同じ記録・条件・種なら、同じ結果になる
    , frModels :: [ModelReport]
    , frCounterpartyEffects :: [CounterpartyEffect]
    , frBstsBands :: [(PeriodKey, Double, Double, Double)]
    -- ^ 月次純現金収支の（対象年月・80%区間下限・中央値・上限）。
    , frBstsActual :: [(PeriodKey, Double)]
    , frDetail :: [(DetailKind, Double)]
    , frWarnings :: [ForecastReportWarning]
    }
    deriving stock (Eq, Show)
