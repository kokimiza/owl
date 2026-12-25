{-# LANGUAGE OverloadedRecordDot #-}

-- | 締めの状態・イベントと、その反映（設計書 6.11）。
module Domain.Closing.State
    ( ClosingState (..)
    , emptyClosings
    , findClose
    , allCloses
    , closedPeriods
    , closedThrough
    , activeClosures
    , latestFirst
    , ClosingEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Closing.Entity
import Domain.Shared.DateRange (rangeEnd)
import Domain.Shared.Reason (Reason)

import Domain.Period.FiscalYear qualified as FY


newtype ClosingState = ClosingState (Map CloseId PeriodClose)
    deriving stock (Data, Eq, Generic, Show)


emptyClosings :: ClosingState
emptyClosings = ClosingState Map.empty


findClose :: CloseId -> ClosingState -> Maybe PeriodClose
findClose i (ClosingState closings) = Map.lookup i closings


-- | 再開された締めも含むすべての締め。
allCloses :: ClosingState -> [PeriodClose]
allCloses (ClosingState closings) = Map.elems closings


closedPeriods :: ClosingState -> Set FY.PeriodId
closedPeriods state =
    Set.fromList
        [period | closure <- activeClosures state, MonthlyPeriod period <- [closeTarget closure]]


closedThrough :: ClosingState -> Maybe Day
closedThrough state = case latestFirst (activeClosures state) of
    [] -> Nothing
    closure : _ -> Just (rangeEnd (closeCoverage closure))


activeClosures :: ClosingState -> [PeriodClose]
activeClosures (ClosingState closings) = filter ((== Active) . closeStatus) (Map.elems closings)


latestFirst :: [PeriodClose] -> [PeriodClose]
latestFirst = sortOn (Down . rangeEnd . closeCoverage)


data ClosingEvent
    = PeriodClosed PeriodClose
    | FiscalYearClosed PeriodClose
    | PeriodReopened CloseId Reason
    | FiscalYearReopened CloseId Reason
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: ClosingState -> ClosingEvent -> ClosingState
applyEvent (ClosingState closings) event = ClosingState $ case event of
    PeriodClosed closed -> Map.insert (closeId closed) closed closings
    FiscalYearClosed closed -> Map.insert (closeId closed) closed closings
    PeriodReopened i reason -> Map.adjust (reopen reason) i closings
    FiscalYearReopened i reason -> Map.adjust (reopen reason) i closings
    where
        reopen reason closed = closed {recordedStatus = Reopened reason}
