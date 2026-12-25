{- | 読み取りモデル：逆仕訳の予定（設計書 6.24.4、MG11〜MG13）。

予定の状態はイベントから導出する。期首を過ぎても確定していない予定は
未処理として示す。
-}
module Query.ReversalView
    ( ReversalPlanStatus (..)
    , ReversalPlanView (..)
    , reversalView
    )
where

import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry
import Domain.Management (ManagementState, isReversalWithdrawn)


data ReversalPlanStatus
    = Planned
    | ReversalDrafted EntryId
    | ReversalPosted EntryId
    | WithdrawnPlan
    deriving stock (Eq, Show)


data ReversalPlanView = ReversalPlanView {
    rpvEntry :: EntryId
    , rpvReverseOn :: Day
    , rpvStatus :: ReversalPlanStatus
    , rpvOverdue :: Bool
    }
    deriving stock (Eq, Show)


reversalView :: Day -> ManagementState -> LedgerState -> [ReversalPlanView]
reversalView today state ledger =
    [ ReversalPlanView
        (entryId e)
        (reverseOn plan)
        status
        (status == Planned && reverseOn plan <= today)
    | e <- findPostedEntries ledger
    , Just plan <- [reversalPlan e]
    , let
        status
            | isReversalWithdrawn (entryId e) state || isJust (reversedBy e) =
                WithdrawnPlan
            | Just made <- Map.lookup (entryId e) drafts =
                (if entryStatus made == Posted then ReversalPosted else ReversalDrafted) (entryId made)
            | otherwise = Planned
    ]
    where
        drafts = standingEntries (\case ScheduledReversalOf original -> Just original; _ -> Nothing) ledger
