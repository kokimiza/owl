{- | 決済時期の説明変数（設計書 6.24.7.2、FR-MGT-009）。

どれも、債権・債務が立った日に分かっていた値だけから作る。後の決済や延滞を入れると、過去の検証が良く見えすぎる。
推定が期間と変数の組合せごとに数えるので、値は粗い刻みに丸める。
-}
module Query.ManagementView.Forecast.Covariate
    ( CounterpartyPast
    , counterpartyPast
    , Arisen (..)
    , isOwed
    , settlementCovariates
    )
where

import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar
    ( Day
    , addDays
    , diffDays
    , toGregorian
    )

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookClearing)
import Domain.Book.Account (AccountType (..), accountType)
import Domain.Clearing (Outstanding (..), outstandingLine, settlementsByLine)
import Domain.Ledger.JournalEntry (lineAmount, lineCounterparty, lineDueDate)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (minor, toMoney)


-- | 取引先ごと・回収と支払いの向きごとの、これまでの延滞と分割払い。
newtype CounterpartyPast = CounterpartyPast (Map (Bool, CounterpartyId) Past)


{- | 期日を過ぎた残額の合計が変わった日とその日の終わりの合計と、初めて一部だけを決済した日。
どちらも、尋ねる日までのものだけを見る。
-}
data Past = Past {
    overdueFrom :: Map Day Integer
    , firstPartialOn :: Maybe Day
    }


-- | 立った（これから立つ）債権・債務。
data Arisen = Arisen {
    arisenOn :: Day
    , arisenAmount :: Integer
    , arisenDue :: Maybe Day
    , arisenOwed :: Bool
    -- ^ こちらが払う側か
    , arisenWith :: Maybe CounterpartyId
    }
    deriving stock (Eq, Show)


isOwed :: Outstanding -> Bool
isOwed item = accountType (outstandingAccount item) == Liability


counterpartyPast :: BookState -> [Outstanding] -> CounterpartyPast
counterpartyPast state items =
    CounterpartyPast
        (Map.map pastOf (Map.fromListWith (<>) [(key, [item]) | item <- items, Just key <- [keyOf item]]))
    where
        settlements = settlementsByLine (bookClearing state)
        settlementsOf item = Map.findWithDefault [] (outstandingLine item) settlements
        keyOf item = (isOwed item,) <$> lineCounterparty (outstandingJournalLine item)
        pastOf ofCounterparty =
            Past {
                overdueFrom = snd (Map.mapAccum (\total change -> (total + change, total + change)) 0 changes)
                , firstPartialOn = minimumOf (mapMaybe partialOn ofCounterparty)
                }
            where
                changes = Map.fromListWith (+) (concatMap overdueChanges ofCounterparty)
        -- 期日の翌日から延滞とし、その日以後の決済で減る
        overdueChanges item = case lineDueDate (outstandingJournalLine item) of
            Nothing -> []
            Just due ->
                (addDays 1 due, amountOf item)
                    : [(max (addDays 1 due) on, negate settled) | (on, settled) <- settlementsOf item]
        -- 最初の決済の日に、残りがあったか
        partialOn item = case Map.lookupMin (Map.fromListWith (+) (settlementsOf item)) of
            Just (on, settled) | settled < amountOf item -> Just on
            _ -> Nothing
        amountOf = minor . toMoney . lineAmount . outstandingJournalLine
        minimumOf days = if null days then Nothing else Just (minimum days)


{- | @asOf@ の時点で分かる説明変数。順に、金額の対数（10 万円を 0）・期日までの月数・立った四半期（第 1 四半期を基準）・
その日にその取引先が延滞していた額の対数・その日までに一部だけの決済があったか。

これから立つものは、延滞と一部の決済を @asOf@ の時点で見る。
-}
settlementCovariates :: CounterpartyPast -> Day -> Arisen -> [Double]
settlementCovariates (CounterpartyPast pasts) asOf arisen =
    [ halves (2 * logTen (arisenAmount arisen)) - 5
    , maybe
        1
        (halves . (/ 15) . fromIntegral . max 0 . min 180 . (`diffDays` arisenOn arisen))
        (arisenDue arisen)
    , quarterIs 2
    , quarterIs 3
    , quarterIs 4
    , maybe 0 ((/ 5) . fromInteger . round . logTen . (+ 1) . overdueOn) past
    , if any (<= known) (past >>= firstPartialOn) then 1 else 0
    ]
    where
        known = min asOf (arisenOn arisen)
        past = arisenWith arisen >>= \counterparty -> Map.lookup (arisenOwed arisen, counterparty) pasts
        overdueOn = maybe 0 snd . Map.lookupLE known . overdueFrom
        quarterIs n = if quarter == n then 1 else 0
        quarter = let (_, month, _) = toGregorian (arisenOn arisen) in (month + 2) `div` 3
        halves :: Double -> Double
        halves x = fromInteger (round x) / 2
        logTen :: Integer -> Double
        logTen = logBase 10 . fromInteger . max 1
