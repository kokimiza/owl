-- | 予測の入力：決済の履歴・未決済の債権債務・予定の入出金
module Query.Forecast.Input
    ( SettlementSegment (..)
    , SettlementObservation (..)
    , DueBasis (..)
    , ForecastItem (..)
    , ScheduledFlow (..)
    , ForecastStep (..)
    , ForecastSpec (..)
    , stepDays
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Word (Word64)

import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))


-- 入力 ----------------------------------------------------------------------

{- | 決済時期を一緒に推定する範囲。相手が払う速さと自分が払う速さは別のものなので、回収と支払いを必ず分ける。
得意先・仕入先でない取引先（税務署・従業員など）も分ける。
-}
data SettlementSegment = FromCustomers | ToSuppliers | FromOthers | ToOthers
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 決済までの期間の観測。決済済みは決済までの期間、未決済は打切りまでの期間。
data SettlementObservation = SettlementObservation {
    soId :: Text
    , soCounterparty :: Maybe CounterpartyId
    , soSegment :: SettlementSegment
    , soAmount :: Integer
    , soDuration :: Int
    , soSettled :: Bool
    , soCovariates :: [Double]
    }
    deriving stock (Eq, Show)


-- | 期日の根拠。
data DueBasis
    = -- | 期日の記録がある
      DueRecorded
    | -- | 同じ取引先の、これまでの期日までの日数の中央値
      DueByCounterparty
    | -- | 同じ区分の、これまでの期日までの日数の中央値
      DueBySegment
    | -- | 参考にする記録がなく、立ってから 28 日とみなした
      DueByDefault
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 未決済の債権債務（金額は入金を正、出金を負）。
data ForecastItem = ForecastItem {
    fiId :: Text
    , fiAmount :: Integer
    , fiStartsIn :: Int
    -- ^ 債権債務が立つまでの日数。既にあるものは 0
    , fiAge :: Int
    -- ^ 既に未決済の期間（日）
    , fiDueIn :: Int
    -- ^ 期日までの期間（ステップ数。負は期日超過）
    , fiDueBasis :: DueBasis
    , fiCovariates :: [Double]
    , fiCounterparty :: Maybe CounterpartyId
    , fiSegment :: SettlementSegment
    }
    deriving stock (Eq, Show)


-- | 定期取引・予定の入出金（ステップ番号は 1 から）。
data ScheduledFlow = ScheduledFlow {
    sfStep :: Int
    , sfAmount :: Integer
    , sfLabel :: Text
    }
    deriving stock (Eq, Show)


data ForecastStep = DayStep | WeekStep
    deriving stock (Eq, Show)


data ForecastSpec = ForecastSpec {
    fsBaseTx :: Maybe (Id 'KTx)
    , fsOrigin :: Day
    , fsHorizon :: Int
    , fsStep :: ForecastStep
    , fsFloor :: Money
    , fsRuns :: Int
    , fsSeed :: Word64
    , fsModel :: Text
    , fsLevels :: [Rational]
    }
    deriving stock (Eq, Show)


stepDays :: ForecastStep -> Int
stepDays = \case
    DayStep -> 1
    WeekStep -> 7
