-- | 予測の入力：決済の履歴・未決済の債権債務・予定の入出金
module Query.Forecast.Input
    ( SettlementObservation (..)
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

import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))


-- 入力 ----------------------------------------------------------------------

-- | 決済までの期間の観測。決済済みは決済までの期間、未決済は打切りまでの期間。
data SettlementObservation = SettlementObservation {
    soId :: Text
    , soCounterparty :: Maybe Text
    , soAmount :: Integer
    , soDuration :: Int
    , soSettled :: Bool
    , soCovariates :: [Double]
    }
    deriving stock (Eq, Show)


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
    , fiCovariates :: [Double]
    , fiCounterparty :: Maybe Text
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
