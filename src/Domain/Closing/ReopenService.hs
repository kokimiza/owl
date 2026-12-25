{-# LANGUAGE OverloadedRecordDot #-}

-- | 締めの解除の判断。後の締めと年度の締めが残っていれば断る（設計書 6.11）。
module Domain.Closing.ReopenService
    ( reopenClose
    )
where

import Data.Foldable (find)

import Domain.Closing.ClosingService
import Domain.Closing.Entity
import Domain.Closing.Error
import Domain.Closing.State
import Domain.Shared.DateRange (containsDay, rangeEnd)
import Domain.Shared.Reason (Reason)


reopenClose :: CloseId -> Reason -> ClosingState -> Either [ClosingError] [ClosingEffect]
reopenClose i reason state = case findClose i state of
    Nothing -> Left [CloseNotFound i]
    Just close
        | closeStatus close /= Active -> Left [CloseAlreadyReopened i]
        | Just later <-
            find
                (\other -> rangeEnd (closeCoverage other) > rangeEnd (closeCoverage close))
                (latestFirst active) ->
            Left [LaterPeriodClosed (closeId later)]
        | otherwise -> case closeTarget close of
            AnnualPeriod _ -> Right [ClosingChanged (FiscalYearReopened i reason)]
            MonthlyPeriod _ -> case find (activeYearContains close) active of
                Just year -> Left [FiscalYearStillClosed (closeId year)]
                Nothing -> Right [ClosingChanged (PeriodReopened i reason)]
    where
        active = activeClosures state
        activeYearContains month year = case closeTarget year of
            AnnualPeriod _ -> containsDay (closeCoverage year) (rangeEnd (closeCoverage month))
            MonthlyPeriod _ -> False
