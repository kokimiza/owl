-- | 届いた契約と、予定の回から作った仕訳の記録の、やり直し（eyrie の設計書 8.4「返済の条件と記帳」「契約・期間配分・期限」）。
module Domain.Book.Step.Contract
    ( redecideContract
    , redecideScheduled
    , findExceeding
    )
where

import Data.Bifunctor (bimap)
import Data.Maybe (listToMaybe)

import Domain.Book (BookError (..))
import Domain.Book.Context
import Domain.Book.Effect (candidateError)
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Contract
import Domain.Contract.AccrualService (receiveInterest)
import Domain.Contract.Schedule (ScheduleItem (..))
import Domain.Contract.Settlement (AllocationBasis (..), Settlement (..))
import Domain.Contract.SettlementService (receivePayment)
import Domain.Event
import Domain.Ledger.Journal (JournalEntry)
import Domain.LegalRule (LegalRuleRef (..), findAdoptedRule, isEffectiveOn, ruleRef)
import Domain.Shared.Occasion (Occasion (..))

import Domain.LegalRule qualified as LegalRule


-- | @knew@ は、その範囲の今の値を、書いた人が知っていたか。
redecideContract
    :: (Cell -> Bool) -> ContractEvent -> BookState -> Either [BookError] [DomainEvent]
redecideContract knew event state =
    bimap
        (map BookContractError)
        (map ContractEvent)
        (decide (receivingContext knew (settlementIn event) state) (commandOf event) (bookContracts state))


{- | 予定の回・利息の見越しと繰延べから作った下書き。回の下書きは、対応付けと同じ記録にある。

対応付けがなければ 'Right' の空の列（記録と違う）になる。
-}
redecideScheduled
    :: (Cell -> Bool)
    -> JournalEntry
    -> ContractId
    -> ScheduleItem
    -> [DomainEvent]
    -> BookState
    -> Either [BookError] [DomainEvent]
redecideScheduled knew entry i item following state = case item of
    InterestThrough day ->
        bimap
            (map candidateError)
            (pure . JournalEvent)
            (receiveInterest (context Nothing) ledger entry i day contracts)
    PlannedPayment key -> case settlementIn =<< listToMaybe [e | ContractEvent e <- take 1 following] of
        Nothing -> Right []
        Just settlement ->
            bimap
                (map candidateError)
                (\(drafted, assigned) -> JournalEvent drafted : map ContractEvent assigned)
                (receivePayment (context (Just settlement)) ledger entry key settlement i contracts)
    where
        context settlement = receivingContext knew settlement state
        ledger = bookLedger state
        contracts = bookContracts state


-- | 合わせると予定の額を超える、書いた人の知らない対応付けの範囲。
findExceeding :: (Cell -> Bool) -> ContractId -> Settlement -> BookState -> Maybe Cell
findExceeding knew i settlement state =
    listToMaybe
        [ SettlementCell i (settledLine other) (settledBy other)
        | other <-
            exceedingBeside (receivingContext knew (Just settlement) state) i settlement (bookContracts state)
        ]


settlementIn :: ContractEvent -> Maybe Settlement
settlementIn = \case
    SettlementAssigned _ settlement -> Just settlement
    _ -> Nothing


-- | 法令の順序は、記録された規則の版で確かめる。並行して新しい版が採用されていても、使った版を採用していればよい。
receivingContext :: (Cell -> Bool) -> Maybe Settlement -> BookState -> ContractContext
receivingContext knew settlement state =
    now {
        statutoryOrder = \day -> case settlementBasis <$> settlement of
            Just (StatutoryOrder ref@(LegalRuleRef i version _))
                | Just rule <- findAdoptedRule i version (bookLegalRules state)
                , ruleRef rule == ref
                , Just (LegalRuleRef current _ _, _) <- statutoryOrder now day
                , current == i
                , LegalRule.review rule /= LegalRule.Draft
                , isEffectiveOn day rule
                , LegalRule.AllocationOrder order <- LegalRule.value rule ->
                    Just (ref, order)
            _ -> statutoryOrder now day
        , hasSeenContent = knew . ContractCell
        , hasSeenTerms = knew . ContractTermsCell
        , hasSeenSettlement = \i key entry -> knew (SettlementCell i key entry)
        }
    where
        now = contractContext Receiving state
