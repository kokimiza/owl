-- | 利息の見越し・繰延べの下書きを、返済の条件から作る判断（設計書 6.34.4, FR-SCH-007）。
module Domain.Contract.AccrualService
    ( InterestCandidate (..)
    , draftInterest
    , receiveInterest
    , interestThroughDay
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (bimap, first)
import Data.Data (Data)
import Data.Foldable (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId, Side (..), opposite)
import Domain.Contract
import Domain.Contract.Agreement (earlierTerms)
import Domain.Contract.Candidate
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Ledger.JournalEntry hiding (applyEvent)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (Money (..))


data InterestCandidate = InterestCandidate {
    interestContract :: ContractId
    , interestThrough :: Day
    , interestAccount :: AccountId
    -- ^ 受取利息・支払利息
    , interestBalanceAccount :: AccountId
    -- ^ 未収利息・未払利息・前受利息・前払利息
    , interestReverseOn :: Maybe Day
    , interestDescription :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 指定した日までの利息の見越し（後払い）・繰延べ（先払い）の下書き。
draftInterest
    :: ContractContext
    -> LedgerState
    -> EntryId
    -> InterestCandidate
    -> ContractState
    -> Either [CandidateError] JournalEvent
draftInterest = draftInterestWith id (contractCounterparty . contractContent)


{- | 届いた、利息の見越し・繰延べの下書きを判断し直す。

額は条件から決まる。条件が並行して変わっていれば、それまでの条件のどれかで同じ記録になることを求める。後の条件で額が
変わることは、断らずに検査（CHK-SCH-01）で示す。
-}
receiveInterest
    :: ContractContext
    -> LedgerState
    -> JournalEntry
    -> ContractId
    -> Day
    -> ContractState
    -> Either [CandidateError] JournalEvent
receiveInterest context ledger entry i day state = do
    (_, agreed) <- contractWithTerms i state
    let
        earlier = if hasSeenTerms context i then [] else earlierTerms agreed
        attempts =
            [ draftInterestWith
                (const terms)
                (counterpartySeen context entry)
                context
                ledger
                (entryId entry)
                candidate
                state
            | terms <- agreed : earlier
            , candidate <- candidates
            ]
    fromMaybe
        (rejected (NoInterestToAccrue day))
        (find (== Right (JournalDrafted entry)) attempts <|> listToMaybe attempts)
    where
        accounts = map lineAccount (journalLines entry)
        candidates =
            [ InterestCandidate {
                interestContract = i
                , interestThrough = day
                , interestAccount = income
                , interestBalanceAccount = balance
                , interestReverseOn = reverseOn <$> reversalPlan entry
                , interestDescription = description entry
                }
            | (income, balance) <- [pair | [a, b] <- [accounts], pair <- [(a, b), (b, a)]]
            ]


draftInterestWith
    :: (AgreedTerms -> AgreedTerms)
    -> (Contract -> Maybe CounterpartyId)
    -> ContractContext
    -> LedgerState
    -> EntryId
    -> InterestCandidate
    -> ContractState
    -> Either [CandidateError] JournalEvent
draftInterestWith termsSeen partyOf context ledger entry candidate state = do
    (contract, agreed) <- fmap termsSeen <$> contractWithTerms i state
    onlyOnce ledger i item
    position <-
        first
            (map (CandidateContractError . TermsRejected))
            (interestThroughDay context agreed day)
    (kind, amount) <-
        maybe (rejected (NoInterestToAccrue day)) Right do
            found <- position
            (,) (positionKind found) <$> positive (minor (positionAmount found))
    let
        counterparty = partyOf contract
        lent = side (agreedTerms agreed) == Lent
        -- 見越しの貸付と繰延べの借入は、残高の科目が借方（未収利息・前払利息）に立つ
        balanceSide = case kind of
            Accrued -> if lent then Debit else Credit
            Unexpired _ -> if lent then Credit else Debit
        balanceLine = lineOf (interestBalanceAccount candidate) balanceSide amount counterparty
        interestLine = lineOf (interestAccount candidate) (opposite balanceSide) amount counterparty
        drafted =
            DraftInput {
                diKind = ClosingAdjustment
                , diDate = day
                , diDescription = interestDescription candidate
                , diLines = if balanceSide == Debit then [balanceLine, interestLine] else [interestLine, balanceLine]
                , diOrigin = FromSchedule i item
                , diPostingKey = Just (schedulePostingKey i item)
                , diReversal = ReversalPlan <$> interestReverseOn candidate
                }
    bimap (map CandidateJournalError) JournalDrafted (createDraftEntry entry drafted)
    where
        i = interestContract candidate
        day = interestThrough candidate
        item = InterestThrough day


-- | 今の条件による、指定した日の終わりの利息の見越し・繰延べ。
interestThroughDay
    :: ContractContext -> AgreedTerms -> Day -> Either [ScheduleError] (Maybe InterestPosition)
interestThroughDay context agreed =
    interestPosition
        (businessCalendar context)
        (agreedTerms agreed)
        (map recordedAmendment (agreedAmendments agreed))
