{- | 期日の記録がない債権・債務の、期日のみなし方（設計書 6.24.7.1）。

同じ取引先のこれまでの期日、なければ同じ区分の期日、どちらもなければ立ってから 28 日とみなす。
みなした期日には必ず根拠を付け、画面に示す。
-}
module Query.ManagementView.Forecast.Due
    ( UsualTerms
    , usualTerms
    , dueOrAssumed
    )
where

import Control.Applicative ((<|>))
import Data.List (sort, (!?))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day, addDays, diffDays)

import Data.Map.Strict qualified as Map

import Domain.Master.Counterparty (CounterpartyId)
import Query.Forecast (DueBasis (..), SettlementSegment)


-- | 立ってから期日までの日数の中央値。取引先ごとと、区分ごと。
data UsualTerms
    = UsualTerms
        (Map (SettlementSegment, CounterpartyId) Integer)
        (Map SettlementSegment Integer)


-- | 期日の記録がある債権・債務（区分・取引先・立った日・期日）から。
usualTerms :: [(SettlementSegment, Maybe CounterpartyId, Day, Day)] -> UsualTerms
usualTerms known =
    UsualTerms
        (medians [((segment, counterparty), days) | (segment, Just counterparty, days) <- spans])
        (medians [(segment, days) | (segment, _, days) <- spans])
    where
        spans = [(segment, counterparty, diffDays due on) | (segment, counterparty, on, due) <- known]
        medians :: Ord k => [(k, Integer)] -> Map k Integer
        medians pairs = Map.mapMaybe median (Map.fromListWith (<>) [(key, [days]) | (key, days) <- pairs])
        median days = sort days !? ((length days - 1) `div` 2)


dueOrAssumed
    :: UsualTerms -> SettlementSegment -> Maybe CounterpartyId -> Day -> Maybe Day -> (Day, DueBasis)
dueOrAssumed (UsualTerms byCounterparty bySegment) segment counterparty on = \case
    Just due -> (due, DueRecorded)
    Nothing ->
        fromMaybe
            (addDays 28 on, DueByDefault)
            (usualOf DueByCounterparty own <|> usualOf DueBySegment kind)
    where
        own = counterparty >>= \i -> Map.lookup (segment, i) byCounterparty
        kind = Map.lookup segment bySegment
        usualOf basis = fmap \days -> (addDays days on, basis)
