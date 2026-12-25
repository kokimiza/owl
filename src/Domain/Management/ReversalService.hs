-- | 期首の取崩しの予定から下書きを作り、予定を取りやめる（設計書 6.24.4、MG11〜MG13）。確定はしない。
module Domain.Management.ReversalService
    ( draftScheduledReversal
    , withdrawReversal
    , unprocessedReversals
    , withdrawReversedPlans
    , reversalWithdrawalsFor
    , reversalPostingKey
    )
where

import Control.Monad (when)
import Data.Bifunctor (bimap)
import Data.Foldable (for_)
import Data.List (sortOn)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (opposite)
import Domain.Ledger.JournalEntry
import Domain.Management.Context
import Domain.Management.Error
import Domain.Management.Event
import Domain.Management.State
import Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason)


{- | 期首の取崩しの下書きを作る（MG11・MG12）。

元の仕訳の全明細の貸借を反転し、'LineTags' を引き継ぐ。会計日は
@reverseOn@。到来前・取りやめ済み・既に下書き／確定がある場合は作らない。
期間が Open でない場合も作らない（J5）。
-}
draftScheduledReversal
    :: ManagementContext
    -> EntryId
    -> EntryId
    -> Day
    -> ManagementState
    -> Either [ManagementError] JournalEvent
draftScheduledReversal ctx newEntry original today state = do
    (entry, plan) <- findStandingPlan ctx original state
    let
        day = reverseOn plan
    when (today < day) (Left [ReversalNotDue original day])
    rejectDrafted ctx original
    case managementPeriodOf ctx day of
        InPeriod _ Open -> Right ()
        _ -> Left [ReversalPeriodNotOpen original day]
    bimap (pure . DraftRejected) JournalDrafted $
        createDraftEntry
            newEntry
            DraftInput {
                diKind = Regular
                , diDate = day
                , diDescription = description entry
                , diLines = map (opposing entry) (journalLines entry)
                , diOrigin = ScheduledReversalOf original
                , diPostingKey = Just (reversalPostingKey original)
                , diReversal = Nothing
                }
    where
        opposing entry line =
            LineInput {
                liAccount = lineAccount line
                , liSubaccount = lineSubaccount line
                , liSide = opposite (lineSide line)
                , liAmount = lineAmount line
                , liCounterparty = lineCounterparty line
                , liDueDate = lineDueDate line
                , liMemo = lineMemo line
                , liResource = lineResource line
                , liTags = effectiveTags state entry line
                }


-- | 仕訳を取り消さずに、予定だけを取りやめる。下書きができた後は、下書きを捨てるか確定を取り消す。
withdrawReversal
    :: ManagementContext
    -> EntryId
    -> Reason
    -> ManagementState
    -> Either [ManagementError] ManagementEvent
withdrawReversal ctx i reason state = do
    _ <- findStandingPlan ctx i state
    rejectDrafted ctx i
    pure (ReversalWithdrawn i reason)


-- | 予定から作った仕訳か下書きが、既にあれば拒否する（MG12）。
rejectDrafted :: ManagementContext -> EntryId -> Either [ManagementError] ()
rejectDrafted ctx original =
    for_ (Map.lookup original (scheduledReversals (managementLedger ctx))) \existing ->
        Left [ReversalAlreadyDrafted original (entryId existing)]


-- | 効力のある仕訳と、取りやめていない期首の取崩しの予定（MG13）。
findStandingPlan
    :: ManagementContext
    -> EntryId
    -> ManagementState
    -> Either [ManagementError] (JournalEntry, ReversalPlan)
findStandingPlan ctx i state = case findEntry i (managementLedger ctx) of
    Nothing -> Left [ReversalEntryNotFound i]
    Just entry
        | entryStatus entry /= Posted -> Left [ReversalEntryNotPosted i]
        | not (null (reversedBy entry)) || isReversalWithdrawn i state -> Left [ReversalAlreadyWithdrawn i]
        | otherwise -> maybe (Left [ReversalPlanMissing i]) (Right . (entry,)) (reversalPlan entry)


-- | 予定の日がその日までに来ていて、まだ下書きもない取崩し（予定の日の順。FR-MGT-004）。
unprocessedReversals :: Day -> ManagementState -> LedgerState -> [(EntryId, Day)]
unprocessedReversals today state ledger =
    sortOn
        snd
        [ (entryId e, reverseOn plan)
        | e <- findPostedEntries ledger
        , Just plan <- [reversalPlan e]
        , reverseOn plan <= today
        , null (reversedBy e)
        , not (isReversalWithdrawn (entryId e) state)
        , entryId e `Map.notMember` made
        ]
    where
        made = scheduledReversals ledger


{- | 仕訳のイベントに含まれる反対仕訳が取り消した仕訳の、期首の取崩しの予定を取りやめる（MG13）。
仕訳を直接取り消したときも、判断や消込の訂正で取り消したときも、同じ規則が働く。理由は取消の理由を引き継ぐ。
-}
withdrawReversedPlans :: LedgerState -> ManagementState -> [JournalEvent] -> [ManagementEvent]
withdrawReversedPlans ledger state events =
    concat
        [ reversalWithdrawalsFor ledger state [target] r
        | JournalDrafted entry <- events
        , ReversalOf target r <- [origin entry]
        ]


{- | 取消・訂正された仕訳の逆仕訳予定を取りやめるイベント（MG13）。

予定を持ち、まだ取りやめていない仕訳についてだけ返す。
-}
reversalWithdrawalsFor
    :: LedgerState -> ManagementState -> [EntryId] -> Reason -> [ManagementEvent]
reversalWithdrawalsFor ledger state targets reason =
    [ ReversalWithdrawn i reason
    | i <- targets
    , Just entry <- [findEntry i ledger]
    , not (null (reversalPlan entry))
    , not (isReversalWithdrawn i state)
    ]


reversalPostingKey :: EntryId -> PostingKey
reversalPostingKey (Id u) = PostingKey ("reversal/" <> UUID.toText u)
