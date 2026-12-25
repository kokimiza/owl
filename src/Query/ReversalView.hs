{- | 読み取りモデル：期首の取崩しの予定（設計書 6.24.4、FR-MGT-004、MG11〜MG13）。

状態は、取崩しの仕訳の今の姿から決める。取り消した取崩しは数えず、訂正した取崩しは訂正後のものを示す。
-}
module Query.ReversalView
    ( ReversalPlanStatus (..)
    , ReversalPlanView (..)
    , reversalView
    , isUnsettled
    , attentionReversals
    )
where

import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry
import Domain.Management (ManagementState, withdrawnReversals)
import Domain.Shared.Reason (Reason)


data ReversalPlanStatus
    = -- | 予定の日がまだ来ていない
      ReversalUpcoming
    | -- | 予定の日が来たが、取崩しも下書きもない
      ReversalDue
    | ReversalDrafted EntryId
    | ReversalPosted EntryId
    | -- | 取りやめた（理由）。取りやめる前に作った取崩しが残っていれば、それも示す
      ReversalCalledOff (Maybe Reason) (Maybe EntryId)
    deriving stock (Eq, Show)


-- | 見越・繰延を計上した仕訳と、その取崩しの予定。
data ReversalPlanView = ReversalPlanView {
    rpvEntry :: JournalEntry
    , rpvReverseOn :: Day
    , rpvStatus :: ReversalPlanStatus
    }
    deriving stock (Eq, Show)


-- | 予定を持つ確定した仕訳すべて（取崩しの日の順）。
reversalView :: Day -> ManagementState -> LedgerState -> [ReversalPlanView]
reversalView today state ledger =
    sortOn
        rpvReverseOn
        [ ReversalPlanView e (reverseOn plan) (statusOf e plan)
        | e <- findPostedEntries ledger
        , Just plan <- [reversalPlan e]
        ]
    where
        made = scheduledReversals ledger
        withdrawn = withdrawnReversals state
        statusOf e plan
            | isJust reason || isJust (reversedBy e) = ReversalCalledOff reason (entryId <$> takedown)
            | Just t <- takedown =
                (if entryStatus t == Posted then ReversalPosted else ReversalDrafted) (entryId t)
            | reverseOn plan <= today = ReversalDue
            | otherwise = ReversalUpcoming
            where
                reason = Map.lookup (entryId e) withdrawn
                takedown = Map.lookup (entryId e) made


-- | 利用者の操作を待っている予定か。確定していない取崩しと、取りやめた後に残った取崩しを含む。
isUnsettled :: ReversalPlanView -> Bool
isUnsettled v = case rpvStatus v of
    ReversalDue -> True
    ReversalDrafted _ -> True
    ReversalCalledOff _ leftover -> isJust leftover
    ReversalUpcoming -> False
    ReversalPosted _ -> False


-- | 画面に並べる予定：操作を待っているものと、これから来るもの。
attentionReversals :: [ReversalPlanView] -> [ReversalPlanView]
attentionReversals = filter \v -> isUnsettled v || rpvStatus v == ReversalUpcoming
