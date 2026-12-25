-- | 予測に加える、予定の入出金とその内訳（設計書 6.24.7.1、FR-MGT-003）。
module Query.ManagementView.Forecast.Planned
    ( plannedOn
    , scheduledFlows
    , plannedRows
    , plannedWarnings
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, diffDays)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookContracts, bookManagement)
import Domain.Book.PlannedCash hiding (plannedOn)
import Domain.Contract (contractContent, findContract)
import Domain.Contract.Content (ContractId, contractTitle)
import Domain.Management (findRecurring, recurringContent, riDescription)
import Domain.Management.Tags (RecurringId)
import Query.Forecast (ScheduledFlow (..))
import Query.ManagementView.ForecastReport
import Query.ManagementView.Selection

import Domain.Book.PlannedCash qualified as Planned


{- | 起点から @weeks@ 週先までの予定。科目や部門で絞ったときは、契約の予定がどちらにも割り当てられていないので、
一部だけを足して偏らせることをせず、入れない。
-}
plannedOn :: ManagementSelection -> BookState -> Int -> Day -> PlannedCash
plannedOn selection state weeks day
    | isNarrowed selection = mempty
    | otherwise = derivePlannedCash day (addDays (fromIntegral (7 * weeks)) day) state


isNarrowed :: ManagementSelection -> Bool
isNarrowed selection = selAccount selection /= Nothing || selDepartment selection /= Nothing


-- | 起点から数えた週に置く。起点の日の分は最初の週に入れる。
scheduledFlows :: BookState -> Day -> PlannedCash -> [ScheduledFlow]
scheduledFlows state origin planned =
    [ ScheduledFlow {
        sfStep = max 1 (fromIntegral ((diffDays (Planned.plannedOn flow) origin + 6) `div` 7))
        , sfAmount = plannedAmount flow
        , sfLabel = sourceName state (plannedBy flow)
        }
    | flow <- plannedFlows planned
    ]


-- | 予定の出どころごとの、件数と合計。
plannedRows :: BookState -> PlannedCash -> [PlannedRow]
plannedRows state planned =
    [ PlannedRow (sourceName state source) count total
    | (source, (count, total)) <- Map.toList (Map.fromListWith add amounts)
    ]
    where
        add (n, a) (m, b) = (n + m, a + b)
        amounts =
            [(plannedBy flow, (1, plannedAmount flow)) | flow <- plannedFlows planned]
                <> [(claimedBy claim, (1, claimAmount claim)) | claim <- plannedClaims planned]


plannedWarnings :: ManagementSelection -> BookState -> PlannedCash -> [ForecastReportWarning]
plannedWarnings selection state planned =
    [ScheduledFlowsExcludedWarning | isNarrowed selection] <> map warningOf (uncounted planned)
    where
        warningOf = \case
            PastWithoutRecord source count -> PastPlannedWarning (sourceName state source) count
            AmountUndecided i count -> AmountUndecidedWarning (recurringName state i) count
            PaymentWithoutRecurring i -> UnlinkedPaymentWarning (contractName state i)
            ScheduleUnavailable i -> ScheduleUnavailableWarning (contractName state i)
            OtherCurrency i -> OtherCurrencyWarning (contractName state i)


sourceName :: BookState -> PlannedSource -> Text
sourceName state = \case
    PlannedByRecurring i -> recurringName state i
    PlannedByContract i -> contractName state i


recurringName :: BookState -> RecurringId -> Text
recurringName state i = foldMap (riDescription . recurringContent) (findRecurring i (bookManagement state))


contractName :: BookState -> ContractId -> Text
contractName state i = foldMap (contractTitle . contractContent) (findContract i (bookContracts state))
