{- | 予定から仕訳の候補を作る判断（設計書 6.34.2〜6.34.4, FR-SCH-007）。契約と元帳の両方を読むので、ドメインサービスに置く。

作るのは下書きだけで、確定は利用者が行う。一つの回から作る仕訳は一つだけ（PS5）。
-}
module Domain.Contract.SettlementService
    ( settlingJournalIn
    , SplitInput (..)
    , PaymentCandidate (..)
    , draftPayment
    , InterestCandidate (..)
    , draftInterest
    , interestThroughDay
    , schedulePostingKey
    , CandidateError (..)
    )
where

import Data.Bifunctor (bimap, first)
import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (AccountId, Side (..), opposite)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Ledger.JournalEntry hiding (applyEvent)
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Money (..), Positive, functionalMoney, mkPositive, toMoney)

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
draftPayment context ledger entry candidate state = do
    (contract, agreed) <- contractWithTerms i state
    planned <- first (map (CandidateContractError . TermsRejected)) (scheduleOf context agreed)
    line <- maybe (rejected (NoSuchPayment key)) Right (firstOf ((== key) . lineKey) planned)
    onlyOnce ledger i item
    let
        owed = owedFor line (effectiveSettlements context agreed key contract)
        order = statutoryOrder context (paymentOn candidate)
    (split, basis) <- case paymentSplit candidate of
        InFull -> Right (owedParts owed, ByContract)
        InStatutoryOrder received -> do
            (_, purposes) <- maybe (rejected (NoStatutoryOrder (paymentOn candidate))) Right order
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
        counterparty = contractCounterparty (contractContent contract)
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
        accountOf purpose =
            maybe (rejected (NoAccountFor purpose)) Right (Map.lookup purpose (paymentAccounts candidate))
        owedParts owed = filter ((> 0) . snd) [(Interest, owedInterest owed), (Principal, owedPrincipal owed)]


-- | 指定した日までの利息の見越し（後払い）・繰延べ（先払い）の下書き。
draftInterest
    :: ContractContext
    -> LedgerState
    -> EntryId
    -> InterestCandidate
    -> ContractState
    -> Either [CandidateError] JournalEvent
draftInterest context ledger entry candidate state = do
    (contract, agreed) <- contractWithTerms i state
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
        counterparty = contractCounterparty (contractContent contract)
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


scheduleOf :: ContractContext -> AgreedTerms -> Either [ScheduleError] [PlannedLine]
scheduleOf context agreed =
    agreedSchedule (businessCalendar context) Nothing agreed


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


firstOf :: (a -> Bool) -> [a] -> Maybe a
firstOf wanted xs = case filter wanted xs of
    x : _ -> Just x
    [] -> Nothing
