-- | ある日に立って予測するための、帳簿から取り出した材料（設計書 6.24.7.1）。
module Query.ManagementView.Forecast.Standing
    ( Standing (..)
    , standingOn
    )
where

import Data.Time.Calendar (Day)

import Domain.Book (BookState)
import Domain.Book.PlannedCash (PlannedCash (plannedClaims))
import Domain.Clearing (Outstanding)
import Query.Forecast
import Query.ManagementView.Forecast.Covariate (counterpartyPast)
import Query.ManagementView.Forecast.Input
import Query.ManagementView.Forecast.Planned
import Query.ManagementView.Selection


data Standing = Standing {
    standingDay :: Day
    , standingMovements :: [CashMovement]
    , standingOriginations :: [Outstanding]
    , standingHistory :: [SettlementObservation]
    , standingItems :: [ForecastItem]
    -- ^ いまある債権・債務
    , standingClaims :: [ForecastItem]
    -- ^ 予定の日に立つ債権・債務
    , standingPlanned :: PlannedCash
    , standingScheduled :: [ScheduledFlow]
    }


-- | @weeks@ 週先までを予測する材料。
standingOn :: ManagementSelection -> Int -> Day -> BookState -> Standing
standingOn selection weeks day state =
    Standing {
        standingDay = day
        , standingMovements = cashMovements state
        , standingOriginations = originations
        , standingHistory = settlementHistoryOn past state day originations
        , standingItems = forecastItemsOn past state day originations
        , standingClaims = claimItemsOn past state day originations (plannedClaims planned)
        , standingPlanned = planned
        , standingScheduled = scheduledFlows state day planned
        }
    where
        originations = receivablesAndPayables selection state day
        past = counterpartyPast state (receivablesAndPayables defaultSelection state day)
        planned = plannedOn selection state weeks day
