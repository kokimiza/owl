{- | 予定から仕訳の候補を作る判断（設計書 6.34.2〜6.34.4, FR-SCH-007）。契約と元帳の両方を読むので、ドメインサービスに置く。

作るのは下書きだけで、確定は利用者が行う。一つの回から作る仕訳は一つだけ（PS5）。
-}
module Domain.Contract.SettlementService
    ( settlingJournalIn
    , SplitInput (..)
    , PaymentCandidate (..)
    , draftPayment
    , receivePayment
    )
where

import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId, opposite)
import Domain.Contract
import Domain.Contract.Candidate
import Domain.Contract.Matching (basisInputOf)
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Ledger.JournalEntry hiding (applyEvent)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (Money (..), Positive, toMoney)

import Domain.Ledger.JournalEntry qualified as Journal


-- | 対応付けの判断に使う、仕訳の今の姿。捨てた下書きは 'Nothing'。
settlingJournalIn :: LedgerState -> EntryId -> Maybe SettlingJournal
settlingJournalIn ledger i = describe <$> findEntry i ledger
    where
        describe entry =
            SettlingJournal {
                journalStanding = standing entry
                , journalOn = accountingDate entry
                , journalAmounts =
                    Map.fromList [(lineNo l, (lineSide l, lineAmount l)) | l <- journalLines entry]
                }
        standing entry
            | entryStatus entry == Draft = StandsAsDraft
            | isJust (reversedBy entry) || entryKind entry == Reversal = StandsCancelled
            | otherwise = StandsPosted


-- | 受け取った（払った）額の内訳の決め方。
data SplitInput
    = -- | 残っている利息と元本の全額
      InFull
    | -- | 一部だけ払われた額を、法令の順序で充てる
      InStatutoryOrder Positive
    | Stated (NonEmpty (SettlementPurpose, Positive)) BasisInput
    deriving stock (Data, Eq, Generic, Show)


data PaymentCandidate = PaymentCandidate {
    paymentContract :: ContractId
    , paymentLine :: LineKey
    , paymentOn :: Day
    , paymentMoney :: AccountId
    -- ^ 入金・出金した科目（預金など）
    , paymentAccounts :: Map SettlementPurpose AccountId
    , paymentSplit :: SplitInput
    , paymentDescription :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 予定の回の、元本と利息を分けた下書きと、その対応付け。

対応付けの検証は、新しい下書きがあるものとした文脈で、単独の対応付けと同じ判断を使う。
-}
draftPayment
    :: ContractContext
    -> LedgerState
    -> EntryId
    -> PaymentCandidate
    -> ContractState
    -> Either [CandidateError] (JournalEvent, [ContractEvent])
draftPayment = draftPaymentWith (contractCounterparty . contractContent)


{- | 届いた、予定の回の下書きを判断し直す。

科目・摘要・内訳は書いた人が選ぶものなので、記録から取る。明細の向き・金額・由来・転記キーと、対応付けが内訳と合うことを
求める。契約の内容が並行して変わっていれば、書いた人の見た相手を受け入れる。
-}
receivePayment
    :: ContractContext
    -> LedgerState
    -> JournalEntry
    -> LineKey
    -> Settlement
    -> ContractId
    -> ContractState
    -> Either [CandidateError] (JournalEvent, [ContractEvent])
receivePayment context ledger entry key settlement i state = do
    money <-
        maybe (rejected (NothingOwed key)) Right (accountAt (length (settlementParts settlement) + 1))
    draftPaymentWith
        (counterpartySeen context entry)
        context
        ledger
        (entryId entry)
        PaymentCandidate {
            paymentContract = i
            , paymentLine = key
            , paymentOn = accountingDate entry
            , paymentMoney = money
            , paymentAccounts =
                Map.fromList
                    [ (partPurpose part, account)
                    | part <- NE.toList (settlementParts settlement)
                    , Just account <- [accountAt (partLine part)]
                    ]
            , paymentSplit =
                Stated
                    (NE.map (\part -> (partPurpose part, partAmount part)) (settlementParts settlement))
                    (basisInputOf (settlementBasis settlement))
            , paymentDescription = description entry
            }
        state
    where
        accountAt n = lineAccount <$> findLine n entry


draftPaymentWith
    :: (Contract -> Maybe CounterpartyId)
    -> ContractContext
    -> LedgerState
    -> EntryId
    -> PaymentCandidate
    -> ContractState
    -> Either [CandidateError] (JournalEvent, [ContractEvent])
draftPaymentWith partyOf context ledger entry candidate state = do
    (contract, agreed) <- contractWithTerms i state
    onlyOnce ledger i item
    (split, basis) <- case paymentSplit candidate of
        InFull -> do
            owed <- owedNow contract agreed
            Right (owedParts owed, ByContract)
        InStatutoryOrder received -> do
            owed <- owedNow contract agreed
            (_, purposes) <-
                maybe
                    (rejected (NoStatutoryOrder (paymentOn candidate)))
                    Right
                    (statutoryOrder context (paymentOn candidate))
            parts <- first (pure . refused) (splitInOrder purposes owed (minor (toMoney received)))
            Right (parts, ByLaw)
        Stated parts basis -> Right (NE.toList (NE.map (fmap (minor . toMoney)) parts), basis)
    amounts <-
        maybe (rejected (NothingOwed key)) Right (nonEmpty =<< traverse (traverse positive) split)
    accounts <- traverse (\(purpose, amount) -> (,,) purpose amount <$> accountOf purpose) amounts
    total <-
        maybe (rejected (NothingOwed key)) Right (positive (sum (NE.map (minor . toMoney . snd) amounts)))
    let
        repaid = settlingSide (side (agreedTerms agreed))
        counterparty = partyOf contract
        drafted =
            DraftInput {
                diKind = Regular
                , diDate = paymentOn candidate
                , diDescription = paymentDescription candidate
                , diLines =
                    [lineOf account repaid amount counterparty | (_, amount, account) <- NE.toList accounts]
                        <> [lineOf (paymentMoney candidate) (opposite repaid) total Nothing]
                , diOrigin = FromSchedule i item
                , diPostingKey = Just (schedulePostingKey i item)
                , diReversal = Nothing
                }
        parts = NE.zipWith (\n (purpose, amount) -> SettlementPart purpose n amount) (1 :| [2 ..]) amounts
    created <- first (map CandidateJournalError) (createDraftEntry entry drafted)
    let
        after = Journal.applyEvent ledger (JournalDrafted created)
    assigned <-
        first (map CandidateContractError) $
            decide
                context {settlingJournal = settlingJournalIn after}
                (AssignSettlement i key entry (Just parts) basis)
                state
    Right (JournalDrafted created, assigned)
    where
        i = paymentContract candidate
        key = paymentLine candidate
        item = PlannedPayment key
        owedNow contract agreed = do
            planned <- first (map (CandidateContractError . TermsRejected)) (scheduleOf context agreed)
            line <- maybe (rejected (NoSuchPayment key)) Right (find ((== key) . lineKey) planned)
            Right (owedFor line (effectiveSettlements context agreed key contract))
        accountOf purpose =
            maybe (rejected (NoAccountFor purpose)) Right (Map.lookup purpose (paymentAccounts candidate))
        owedParts owed = filter ((> 0) . snd) [(Interest, owedInterest owed), (Principal, owedPrincipal owed)]


scheduleOf :: ContractContext -> AgreedTerms -> Either [ScheduleError] [PlannedLine]
scheduleOf context agreed =
    agreedSchedule (businessCalendar context) Nothing agreed
