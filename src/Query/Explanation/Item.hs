-- | 未消込明細の当初・充当・残り（FR-TRC-012）
module Query.Explanation.Item
    ( ItemSettlement (..)
    , ItemExplanation (..)
    , explainItem
    )
where

import Data.List (sortOn)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Time.Calendar (Day)

import Domain.Book (bookChart, bookClearing, bookLedger)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Money (..), functionalMoney, minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability

import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Ledger.Journal qualified as Journal


-- 未消込明細 -----------------------------------------------------------------

data ItemSettlement = ItemSettlement {
    itemSettlementClearing :: Clearing.ClearingId
    , itemSettlementCounterpart :: LineId
    , itemSettlementAmount :: Money
    , itemSettlementAppliedOn :: Day
    , itemSettlementWithdrawal :: Maybe (Reason, Maybe Clearing.ClearingId)
    -- ^ 取り消された充当の理由と、訂正で置き換えた消込
    }
    deriving stock (Eq, Show)


data ItemExplanation = ItemExplanation {
    itemLine :: LineId
    , itemAccount :: Account.AccountId
    , itemAsOf :: Maybe Day
    -- ^ 指定した時点。なければすべての記録
    , itemOriginal :: Money
    , itemSettled :: Money
    , itemRemaining :: Money
    , itemSettlements :: [ItemSettlement]
    , itemWithdrawnSettlements :: [ItemSettlement]
    , itemSourceEntry :: Journal.EntryId
    , itemSourceOrigin :: Journal.Origin
    , itemGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 未消込明細：当初・充当・残額（FR-TRC-012）。
指定日までに適用された消込だけを数え、後日の消込・取消を過去にあったように見せない
（FR-GRP-010）。取消された充当は理由とともに分けて示す。
-}
explainItem :: TraceProjection -> LineId -> Maybe Day -> Either TraceError ItemExplanation
explainItem projection line asOf =
    case Journal.findLineById line (bookLedger state) of
        Nothing -> Left (UnknownNode (EntityNode (RefLine line)))
        Just (entry, journalLine)
            | not (isOpenItem entry journalLine) -> Left (NotOpenItem line)
            | otherwise ->
                let
                    original = minor (toMoney (Journal.lineAmount journalLine))
                    touching =
                        sortOn (\s -> (itemSettlementAppliedOn s, itemSettlementClearing s)) $
                            [ ItemSettlement
                                (Clearing.clearingId clearing)
                                counterpart
                                (toMoney (Clearing.allocatedAmount allocation))
                                (Clearing.appliedOn clearing)
                                (withdrawalOf clearing)
                            | clearing <- Clearing.findAllClearings (bookClearing state)
                            , maybe True (Clearing.appliedOn clearing <=) asOf
                            , allocation <- Clearing.allocationList clearing
                            , Just counterpart <- [counterpartOf allocation]
                            ]
                    active = [s | s <- touching, isNothing (itemSettlementWithdrawal s)]
                    withdrawn = [s | s <- touching, isJust (itemSettlementWithdrawal s)]
                    settled = sum [minor (itemSettlementAmount s) | s <- active]
                in
                    Right
                        ItemExplanation {
                            itemLine = line
                            , itemAccount = Journal.lineAccount journalLine
                            , itemAsOf = asOf
                            , itemOriginal = functionalMoney original
                            , itemSettled = functionalMoney settled
                            , itemRemaining = functionalMoney (original - settled)
                            , itemSettlements = active
                            , itemWithdrawnSettlements = withdrawn
                            , itemSourceEntry = Journal.entryId entry
                            , itemSourceOrigin = Journal.origin entry
                            , itemGaps =
                                provenanceGaps $
                                    provenance projection (EntityNode (RefJournal (Journal.entryId entry)))
                            }
    where
        state = projectionState projection
        isOpenItem entry journalLine =
            maybe Journal.isActive (Journal.isActiveOn (bookLedger state)) asOf entry
                && any Account.openItem (Account.findAccount (Journal.lineAccount journalLine) (bookChart state))
        counterpartOf allocation
            | Clearing.origination allocation == line = Just (Clearing.resolution allocation)
            | Clearing.resolution allocation == line = Just (Clearing.origination allocation)
            | otherwise = Nothing
        withdrawalOf clearing = case Clearing.clearingStatus clearing of
            Clearing.Active -> Nothing
            Clearing.Cancelled reason ->
                Just
                    ( reason
                    , listToMaybe
                        [ Clearing.clearingId successor
                        | successor <- Clearing.findAllClearings (bookClearing state)
                        , Clearing.replaces successor == Just (Clearing.clearingId clearing)
                        ]
                    )
