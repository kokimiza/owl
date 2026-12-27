-- | 契約・返済・期限と、納税者・税務・申告の記録の、並べ方を変えて試す記録（FR-EYR-118）。
module AgreementSteps
    ( agreementBook
    , hasTermsChange
    , hasPayment
    , hasAccrual
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Domain.Book
import Domain.Book.Step (Judged (..))
import Domain.Contract hiding (applyEvent, commandOf, decide)
import Domain.Contract.AccrualService (InterestCandidate (..))
import Domain.Contract.Apportionment
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.SettlementService
    ( PaymentCandidate (..)
    , SplitInput (..)
    )
import Domain.Deadline (DeadlineCategory (..), DeadlineCommand (..), DeadlineKey (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (Origin (..))
import Domain.LegalRule (LegalRuleCommand (..), RuleSet)
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyId
    , CounterpartyInput (..)
    , CounterpartyRole (..)
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money (Currency (..), Money (..), RoundingMethod (..))
import Domain.Shared.Reason (mkReason)
import Eyrie (CommitId)
import Test.QuickCheck hiding (Positive)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal

import LedgerSteps
import Steps
import TaxSteps


-- | 使う値。組み立てに失敗しうるので、帳簿と一緒に一度だけ作る。
data Material = Material {
    taxes :: TaxMaterial
    , spring :: ApportionmentTerms
    , financing :: FinancingTerms
    }


-- | 支払いのある賃貸借・借入・期間配分、返済に当てられる仕訳、一つの課税期間と判定・申告がある帳簿。
agreementBook
    :: RuleSet -> Either String (Judged CommitId, CommitId -> BookState -> Gen [BookCommand])
agreementBook set = do
    base <- ledgerBook
    made <- materialOf set
    reason <- first show (mkReason "理由一")
    files <- maybe (Left "file") Right (traverse (uncurry fileOf) [(i' 80, 'a'), (i' 81, 'b')])
    amounts <- maybe (Left "amount") Right (traverse positive [1000, 40000])
    let
        run judged command = do
            events <- first show (decide command (judgedBook judged))
            pure judged {judgedBook = foldl' applyEvent (judgedBook judged) events}
    book <-
        foldM
            run
            base
            ( [ WriteLegalRules (AdoptRuleSet set)
              , WriteCounterparty (RegisterCounterparty (i' 70) (party "甲社"))
              , WriteCounterparty (RegisterCounterparty (i' 71) (party "乙社"))
              , WriteFact
                    ( Fact.RecordFact
                        (Fact.KnowledgeInput workday Nothing)
                        (i' 40)
                        Fact.AsConfirmed
                        (Fact.Manual reason)
                        ( Fact.FactContent
                            Fact.Purchase
                            (Fact.FactDates workday Nothing Nothing Nothing Nothing)
                            "購入"
                            Nothing
                            (Money JPY 1000)
                            []
                            Nothing
                        )
                    )
              ]
                <> [WriteEvidence (Evidence.AcquireEvidence (i' n) file) | (n, file) <- zip [82, 83] files]
                <> map
                    WriteContract
                    [ RegisterContract lease (rent "事務所" (Just (i' 70)) (fromGregorian 2026 11 1))
                    , RegisterContract loan borrowing
                    , AgreeTerms loan (financing made)
                    , ApportionAmount lease (spring made)
                    ]
                <> concat
                    [ posted (i' n) (entry reason (fromGregorian 2026 12 31) 9 5 amount)
                    | (n, amount) <- zip [60, 61] amounts
                    ]
                <> taxRecords (taxes made)
            )
    pure (book, commandsWith made)


materialOf :: RuleSet -> Either String Material
materialOf set = do
    taxMaterial <- taxMaterialOf set
    served <- range (fromGregorian 2026 12 1) (fromGregorian 2027 5 31)
    premium <- amountOf 60000
    borrowed <- amountOf 400000
    each' <- amountOf 100000
    pure
        Material {
            taxes = taxMaterial
            , spring = ApportionmentTerms PaidInAdvance premium served ByCalendarMonth Down
            , financing =
                FinancingTerms
                    Borrowed
                    (AtInception (fromGregorian 2026 11 30) borrowed)
                    ((fromGregorian 2026 11 30, 365 / 10000) :| [])
                    (LevelPrincipal each')
                    (DueDateRule (fromGregorian 2026 12 31) EndOfMonth 1 4 KeepDueDate)
                    (InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down)
            }
    where
        range a b = maybe (Left "range") Right (mkDateRange a b)
        amountOf n = maybe (Left "amount") Right (positive n)


lease, loan :: ContractId
lease = i' 50
loan = i' 51


workday :: Day
workday = fromGregorian 2026 11 10


party :: Text -> CounterpartyInput
party name = CounterpartyInput name Nothing Nothing Nothing Nothing (Supplier :| [])


fileOf :: Evidence.ArtifactId -> Char -> Maybe Evidence.EvidenceInput
fileOf artifact c = do
    hash <- either (const Nothing) Just (Evidence.mkContentHash (T.replicate 64 (T.singleton c)))
    pure
        ( Evidence.electronicOriginal
            artifact
            hash
            10
            "a.pdf"
            (UTCTime workday 43200)
            (declaredUser "試験")
            Evidence.Receipt
        )


rent :: Text -> Maybe CounterpartyId -> Day -> ContractInput
rent name who from =
    ContractInput {
        contractTitle = name
        , contractKind = LeaseContract
        , contractCounterparty = who
        , contractStartsOn = from
        , contractEndsOn = Nothing
        , contractRenewal = NoRenewal
        , contractNoticeDays = 0
        , contractPayment = Just (PaymentTerms (Money JPY 1000) (BillingCycle 1) (fromGregorian 2026 11 30))
        , contractNote = Nothing
        }


borrowing :: ContractInput
borrowing =
    (rent "借入" (Just (i' 70)) (fromGregorian 2026 11 30)) {
        contractKind = LoanContract
        , contractPayment = Nothing
        }


-- | 同じ対象に当たりやすいよう、選択肢を少なくする。
commandsWith :: Material -> CommitId -> BookState -> Gen [BookCommand]
commandsWith made name state =
    frequency
        [ (5, one' WriteContract contents)
        , (6, one' WriteContract conditions)
        ,
            ( 6
            , ( \key split post ->
                    DraftSchedulePayment (fresh name) (candidate key split)
                        : [WriteJournal (Journal.Post (fresh name) []) | post]
              )
                <$> line
                <*> oneof
                    [ pure InFull
                    , InStatutoryOrder <$> amount
                    , (\n -> Stated ((Principal, n) :| [])) <$> amount <*> elements [ByContract, ByLaw]
                    ]
                <*> arbitrary
            )
        ,
            ( 4
            , one'
                WriteContract
                ( (\key n paid -> AssignSettlement loan key (i' n) (Just (SettlementPart Principal 1 paid :| [])))
                    <$> line
                    <*> elements [60, 61]
                    <*> amount
                    <*> elements [ByContract, ByLaw]
                )
            )
        , (2, one' WriteContract (WithdrawSettlement loan <$> line <*> entryIn <*> why))
        ,
            ( 2
            , (\i r -> [WriteJournal (Journal.Reverse i (fresh name) (fromGregorian 2026 12 31) r)])
                <$> entryIn
                <*> why
            )
        ,
            ( 4
            , ( \on ->
                    [ DraftScheduleInterest
                        (fresh name)
                        InterestCandidate {
                            interestContract = loan
                            , interestThrough = on
                            , interestAccount = i' 7
                            , interestBalanceAccount = i' 9
                            , interestReverseOn = Nothing
                            , interestDescription = "利息"
                            }
                    ]
              )
                <$> elements [fromGregorian 2026 12 15, fromGregorian 2027 1 15]
            )
        ,
            ( 4
            , one'
                WriteDeadline
                ( oneof
                    [ (`CompleteDeadline` workday) <$> deadline <*> elements [Nothing, Just "郵送"]
                    , ReopenDeadline <$> deadline <*> why
                    ]
                )
            )
        , (17, taxCommands (taxes made) name state)
        ]
    where
        one' wrap = fmap (pure . wrap)
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        amount = elements (mapMaybe positive [1000, 40000])
        line = elements [Installment 1, Installment 1, Installment 2, PrepaymentLine 1]
        entryIn = elements (i' 60 : i' 61 : Journal.findAllEntryIds (bookLedger state))
        candidate key split =
            PaymentCandidate {
                paymentContract = loan
                , paymentLine = key
                , paymentOn = fromGregorian 2026 12 31
                , paymentMoney = i' 5
                , paymentAccounts = Map.fromList [(Interest, i' 7), (Principal, i' 9)]
                , paymentSplit = split
                , paymentDescription = "返済"
                }
        deadline =
            elements
                [ TaxDeadlineKey "income-tax.filing" (mainPeriod (taxes made))
                , ContractDeadlineKey lease ContractPayment (fromGregorian 2027 1 31)
                ]
        contents =
            oneof
                [ (\t who from -> ChangeContract lease (rent t who from))
                    <$> elements ["事務所", "倉庫"]
                    <*> elements [Just (i' 70), Nothing]
                    <*> elements [fromGregorian 2026 11 1, fromGregorian 2027 1 15]
                    <*> why
                , (\who -> ChangeContract loan borrowing {contractCounterparty = who})
                    <$> elements [Just (i' 71), Nothing]
                    <*> why
                , TerminateContract
                    <$> elements [lease, loan]
                    <*> elements [fromGregorian 2026 12 31, fromGregorian 2027 1 31]
                    <*> why
                , LinkContractEvidence lease <$> elements [i' 82, i' 83] <*> why
                , UnlinkContractEvidence lease <$> elements [i' 82, i' 83] <*> why
                , (\n -> ApportionAmount lease (spring made) {apportionedTotal = n}) <$> amount
                , (\n -> EndApportionment lease n (fromGregorian 2027 2 1) (Money JPY 0)) <$> elements [1, 2] <*> why
                , RetractApportionment lease <$> elements [1, 2] <*> why
                ]
        conditions =
            oneof
                [ (\on rate -> AmendTerms loan on (ChangeRate rate))
                    <$> amendedOn
                    <*> elements [1 / 100, 10 / 100]
                    <*> why
                , (\on n -> RecordPrepayment loan on (Prepayment n KeepPayment PayWithPrepayment))
                    <$> amendedOn
                    <*> amount
                    <*> why
                , (\n -> StateCounterpartySchedule loan (stated n)) <$> elements [900, 1000]
                , WithdrawCounterpartySchedule loan <$> elements [1, 2] <*> why
                ]
        amendedOn = elements [fromGregorian 2026 12 10, fromGregorian 2027 1 10]
        stated n =
            CounterpartySchedule
                (fromGregorian 2026 12 1)
                (i' 82)
                (StatedPayment 1 (fromGregorian 2026 12 31) (Money JPY 100000) (Money JPY n) Nothing :| [])


hasTermsChange
    , hasPayment
    , hasAccrual
        :: Map CommitId Written -> Bool
hasTermsChange = wroteAny \case
    ContractEvent (ContractTermsAmended {}) -> True
    ContractEvent (PrepaymentAgreed {}) -> True
    _ -> False
hasPayment = wroteAny \case ContractEvent (SettlementAssigned _ _) -> True; _ -> False
hasAccrual = wroteAny \case
    JournalEvent (Journal.JournalDrafted e) | FromSchedule _ (InterestThrough _) <- Journal.origin e -> True
    _ -> False
