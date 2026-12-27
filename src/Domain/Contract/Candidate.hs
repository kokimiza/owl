-- | 予定から仕訳の候補を作る判断の、共通の部分（設計書 6.34.3, PS5）。
module Domain.Contract.Candidate
    ( CandidateError (..)
    , schedulePostingKey
    , counterpartySeen
    , contractWithTerms
    , onlyOnce
    , lineOf
    , refused
    , rejected
    , positive
    )
where

import Data.Data (Data)
import Data.Maybe (mapMaybe)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (AccountId, Side)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Ledger.JournalEntry hiding (applyEvent)
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Positive, functionalMoney, mkPositive)


data CandidateError
    = CandidateContractError ContractError
    | CandidateJournalError JournalError
    deriving stock (Data, Eq, Generic, Show)


schedulePostingKey :: ContractId -> ScheduleItem -> PostingKey
schedulePostingKey (Id contract) item =
    PostingKey (T.intercalate "/" ["schedule", UUID.toText contract, named])
    where
        named = case item of
            PlannedPayment OpeningInterest -> "opening"
            PlannedPayment (Installment n) -> T.show n
            PlannedPayment (PrepaymentLine n) -> "prepayment-" <> T.show n
            InterestThrough day -> "interest-" <> T.show day


-- | 契約の相手。契約の今の内容を書いた人が知らなければ、記録した明細の相手（登録のあるもの）とする。
counterpartySeen :: ContractContext -> JournalEntry -> Contract -> Maybe CounterpartyId
counterpartySeen context entry contract
    | hasSeenContent context (contractId contract) = now
    | otherwise = case mapMaybe lineCounterparty (journalLines entry) of
        party : _ | counterpartyExists context party -> Just party
        [] -> Nothing
        _ -> now
    where
        now = contractCounterparty (contractContent contract)


contractWithTerms :: ContractId -> ContractState -> Either [CandidateError] (Contract, AgreedTerms)
contractWithTerms i state = do
    contract <- maybe (failed (ContractNotFound i)) Right (findContract i state)
    agreed <- maybe (failed (TermsNotAgreed i)) Right (contractTerms contract)
    Right (contract, agreed)
    where
        failed = Left . pure . CandidateContractError


-- | 同じ回の仕訳がないこと。取り消したものは数えないので、取り消した後には作り直せる。
onlyOnce :: LedgerState -> ContractId -> ScheduleItem -> Either [CandidateError] ()
onlyOnce ledger i item =
    case [ e
         | e <- findDraftEntries ledger <> findActiveEntries ledger
         , postingKey e == Just (schedulePostingKey i item)
         ] of
        [] -> Right ()
        existing : _ -> rejected (CandidateAlreadyMade item (entryId existing))


lineOf :: AccountId -> Side -> Positive -> Maybe CounterpartyId -> LineInput
lineOf account on amount counterparty =
    LineInput {
        liAccount = account
        , liSubaccount = Nothing
        , liSide = on
        , liAmount = amount
        , liCounterparty = counterparty
        , liDueDate = Nothing
        , liMemo = Nothing
        , liResource = Nothing
        , liTags = emptyLineTags
        }


refused :: SettlementError -> CandidateError
refused = CandidateContractError . SettlementRejected


rejected :: SettlementError -> Either [CandidateError] a
rejected = Left . pure . refused


positive :: Integer -> Maybe Positive
positive = either (const Nothing) Just . mkPositive . functionalMoney
