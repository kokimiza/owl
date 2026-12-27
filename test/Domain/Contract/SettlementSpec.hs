module Domain.Contract.SettlementSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, addDays)
import Test.Hspec hiding (context, pending)
import Test.QuickCheck hiding (once, reason)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.SettlementService
import Domain.Ledger.JournalEntry
    ( DraftInput (..)
    , EntryId
    , EntryKind (..)
    , JournalEntry
    , JournalEvent (..)
    , LedgerState
    , LineInput (..)
    , Origin (..)
    , ReversalPlan (..)
    , createDraftEntry
    , emptyLedger
    , entryKind
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    , origin
    , reversalPlan
    )
import Domain.LegalRule.Ref
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Money
import Support.Fixtures

import Domain.Ledger.JournalEntry qualified as Journal


-- | 100 万円を年 3.65%（1 日 100 円）で、月末ごとに 4 回。1 回目は利息 2,800 円と元本 250,000 円。
loan :: FinancingTerms
loan =
    FinancingTerms {
        side = Lent
        , opening = AtInception (day 2027 1 31) (pos 1000000)
        , rates = (day 2027 1 31, 365 / 10000) :| []
        , repayment = LevelPrincipal (pos 250000)
        , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
        , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
        }


content :: ContractInput
content = ContractInput "運転資金の貸付" LoanContract Nothing (day 2027 1 31) Nothing NoRenewal 0 Nothing Nothing


orderRule :: LegalRuleRef
orderRule =
    LegalRuleRef
        (constantRuleId "civil-code.payment-allocation")
        (assured (mkRuleVersion 1))
        PrimarySourceChecked


-- | 帳簿にある仕訳と、2020-04-01 から効く充当の順序。
contextWith :: [(EntryId, SettlingJournal)] -> ContractContext
contextWith journals =
    ContractContext {
        counterpartyExists = const True
        , evidenceExists = const True
        , businessCalendar = const (Just True)
        , settlingJournal = (`Map.lookup` Map.fromList journals)
        , statutoryOrder = \on ->
            if on >= day 2020 4 1 then Just (orderRule, Fees :| [Interest, Principal]) else Nothing
        }


-- | 預金の借方と、利息・元本の貸方。
receipt :: Day -> Integer -> Integer -> SettlingJournal
receipt on interestPaid principalPaid =
    SettlingJournal StandsPosted on $
        Map.fromList
            [ (1, (Debit, pos (interestPaid + principalPaid)))
            , (2, (Credit, pos interestPaid))
            , (3, (Credit, pos principalPaid))
            ]


first, second :: EntryId
first = mkId 501
second = mkId 502


contract, another :: ContractId
contract = mkId 1
another = mkId 2


contractsAfter :: ContractContext -> [ContractCommand] -> Either [ContractError] ContractState
contractsAfter context = go start
    where
        go state = \case
            [] -> Right state
            c : rest -> decide context c state >>= \events -> go (foldl' applyEvent state events) rest
        start =
            foldl'
                applyEvent
                emptyContracts
                [ ContractRegistered contract content
                , ContractTermsAgreed contract loan
                , ContractRegistered another content
                , ContractTermsAgreed another loan
                ]


attempt
    :: ContractContext -> [ContractCommand] -> ContractCommand -> Either [ContractError] [ContractEvent]
attempt context earlier command = contractsAfter context earlier >>= decide context command


parts :: [(SettlementPurpose, Int, Integer)] -> Maybe (NonEmpty SettlementPart)
parts chosen = NE.nonEmpty [SettlementPart purpose n (pos amount) | (purpose, n, amount) <- chosen]


refusedWith :: Either [ContractError] a -> SettlementError -> Expectation
refusedWith result problem = either Just (const Nothing) result `shouldBe` Just [SettlementRejected problem]


payment :: PaymentCandidate
payment =
    PaymentCandidate {
        paymentContract = contract
        , paymentLine = Installment 1
        , paymentOn = day 2027 2 28
        , paymentMoney = aid 10
        , paymentAccounts = Map.fromList [(Interest, aid 20), (Principal, aid 30)]
        , paymentSplit = InFull
        , paymentDescription = "1 回目の返済"
        }


draftOf :: Either e (JournalEvent, b) -> Maybe JournalEntry
draftOf = \case
    Right (JournalDrafted entry, _) -> Just entry
    _ -> Nothing


figures :: JournalEntry -> [(Side, Integer)]
figures entry = [(lineSide l, minor (toMoney (lineAmount l))) | l <- journalLines entry]


accrued :: FinancingTerms -> Day -> Either [ScheduleError] (Maybe (PositionKind, Integer))
accrued terms on =
    fmap
        (fmap (\p -> (positionKind p, minor (positionAmount p))))
        (interestPosition (const (Just True)) terms [] on)


spec :: Spec
spec = do
    describe "FR-SCH-006 予定の回と仕訳の対応付け" $ do
        let
            context =
                contextWith
                    [(first, receipt (day 2027 2 28) 2800 250000), (second, receipt (day 2027 2 28) 2800 250000)]
            assign key entry chosen basis = AssignSettlement contract key entry chosen basis
        it "内訳を省くと、残りとちょうど同じ額の利息と元本の明細を当て、仕訳は変えない" $
            attempt context [] (assign (Installment 1) first Nothing ByContract)
                `shouldBe` Right
                    [ SettlementAssigned contract $
                        Settlement
                            (Installment 1)
                            first
                            (SettlementPart Interest 2 (pos 2800) :| [SettlementPart Principal 3 (pos 250000)])
                            AgreedInContract
                    ]
        it "同じ額の明細が二つあるときは、どちらかを選ばずに断る" $ do
            let
                twice =
                    SettlingJournal StandsPosted (day 2027 2 28) $
                        Map.fromList [(1, (Credit, pos 2800)), (2, (Credit, pos 2800)), (3, (Credit, pos 250000))]
            attempt (contextWith [(first, twice)]) [] (assign (Installment 1) first Nothing ByContract)
                `refusedWith` PartsNotObvious first
        it "予定にない回・ない仕訳・取り消した仕訳・元本の始まる前の仕訳を断る" $ do
            let
                standing s = contextWith [(first, (receipt (day 2027 2 28) 2800 250000) {journalStanding = s})]
            attempt context [] (assign (Installment 5) first Nothing ByContract)
                `refusedWith` NoSuchPayment (Installment 5)
            attempt context [] (assign (Installment 1) (mkId 599) Nothing ByContract)
                `refusedWith` SettlingJournalNotFound (mkId 599)
            attempt (standing StandsCancelled) [] (assign (Installment 1) first Nothing ByContract)
                `refusedWith` SettlingJournalCancelled first
            attempt
                (contextWith [(first, receipt (day 2027 1 30) 2800 250000)])
                []
                (assign (Installment 1) first Nothing ByContract)
                `refusedWith` PaidBeforeOpening (day 2027 1 30)
            attempt
                (contextWith [(first, receipt (day 2027 1 31) 2800 250000)])
                []
                (assign (Installment 1) first Nothing ByContract)
                `shouldSatisfy` isRight
        it "返済を表す向きでない明細と、仕訳にない明細を断る" $ do
            attempt context [] (assign (Installment 1) first (parts [(Principal, 1, 100)]) ByContract)
                `refusedWith` SettlingLineOnWrongSide first 1
            attempt context [] (assign (Installment 1) first (parts [(Principal, 9, 100)]) ByContract)
                `refusedWith` SettlingLineNotFound first 9
        it "PS6 一つの明細を、契約をまたいで額を超えて充てない。ちょうどの額までは充てられる" $ do
            let
                used amount = AssignSettlement another (Installment 1) first (parts [(Principal, 3, amount)]) ByContract
                half = assign (Installment 1) first (parts [(Principal, 3, 100000)]) ByContract
            attempt context [half] (used 150001) `refusedWith` SettlingLineExceeded first 3 150000 150001
            shouldAccept (attempt context [half] (used 150000))
        it "PS6 一回の対応付けの中で同じ明細を分けて使うときも、合計で確かめる" $
            attempt
                context
                []
                (assign (Installment 1) first (parts [(Principal, 3, 200000), (Interest, 3, 60000)]) ByContract)
                `refusedWith` SettlingLineExceeded first 3 250000 260000
        it "同じ回と仕訳の組は一度だけ。取り消すと理由が残り、もう一度対応付けられる" $ do
            let
                once = assign (Installment 1) first Nothing ByContract
                undo = WithdrawSettlement contract (Installment 1) first why
            attempt context [once] once `refusedWith` AlreadyMatched (Installment 1) first
            attempt context [] undo `refusedWith` SettlementNotMatched (Installment 1) first
            attempt context [once] undo
                `shouldBe` Right [SettlementWithdrawn contract (Installment 1) first why]
            shouldAccept (attempt context [once, undo] once)
        it "条件のない契約には対応付けられない" $
            decide
                context
                (assign (Installment 1) first Nothing ByContract)
                (applyEvent emptyContracts (ContractRegistered contract content))
                `shouldBe` Left [TermsNotAgreed contract]
        it "予定より多い額も、内訳を示せば記録できる（差は予定表で見せる）" $
            shouldAccept
                ( attempt
                    (contextWith [(first, receipt (day 2027 2 28) 3000 250000)])
                    []
                    (assign (Installment 1) first (parts [(Interest, 2, 3000), (Principal, 3, 250000)]) ByContract)
                )

    describe "FR-SCH-006 民法489条・490条 充てる順序" $ do
        let
            short =
                contextWith [(first, receipt (day 2027 3 5) 1000 99000), (second, receipt (day 2027 3 9) 1800 1000)]
            assign entry chosen basis = AssignSettlement contract (Installment 1) entry (parts chosen) basis
        it "法令の順序では、利息が残っているのに元本に充てたものを断る" $
            attempt short [] (assign first [(Interest, 2, 1000), (Principal, 3, 99000)] ByLaw)
                `refusedWith` OrderNotFollowed Interest Principal
        it "先の支払いで利息が済んでいれば、残りは元本に充てられ、使った規則の版を残す" $
            attempt
                short
                [assign first [(Interest, 2, 1000)] ByLaw]
                (assign second [(Interest, 2, 1800), (Principal, 3, 1000)] ByLaw)
                `shouldBe` Right
                    [ SettlementAssigned contract $
                        Settlement
                            (Installment 1)
                            second
                            (SettlementPart Interest 2 (pos 1800) :| [SettlementPart Principal 3 (pos 1000)])
                            (StatutoryOrder orderRule)
                    ]
        it "当事者の合意か契約の定めがあれば、別の順序で充てられ、合意の内容を残す" $ do
            let
                agreed = reason "元本から充てることを 3 月 5 日のメールで合意"
                chosen = [(Principal, 3, 99000)]
            fmap (map basisOf) (attempt short [] (assign first chosen (ByAgreement agreed)))
                `shouldBe` Right [Just (AgreedByParties agreed)]
            fmap (map basisOf) (attempt short [] (assign first chosen ByContract))
                `shouldBe` Right [Just AgreedInContract]
        it "規則が効力を持つ日より前の支払いは、法令の順序と言わない（施行日の前日と当日）" $ do
            let
                early on = contextWith [(first, receipt on 2800 250000)]
                old =
                    loan {
                        opening = AtInception (day 2020 1 31) (pos 1000000)
                        , rates = (day 2020 1 31, 365 / 10000) :| []
                        , dueDates = (dueDates loan) {firstDueOn = day 2020 3 31}
                        }
                state =
                    foldl'
                        applyEvent
                        emptyContracts
                        [ContractRegistered contract content, ContractTermsAgreed contract old]
                tried on = decide (early on) (assign first [(Interest, 2, 2800)] ByLaw) state
            tried (day 2020 3 31) `refusedWith` NoStatutoryOrder (day 2020 3 31)
            shouldAccept (tried (day 2020 4 1))
        it "受け取った額を順に充てると、合計は受け取った額で、先のものが済むまで後に回らない" $
            checkCoverage $
                forAll ((,,) <$> choose (0, 5000) <*> choose (0, 5000) <*> choose (1, 12000)) $ \(i, p, received) ->
                    let
                        result = splitInOrder (Fees :| [Interest, Principal]) (Owed i p) received
                    in
                        cover 20 (received > i + p) "多すぎる" $
                            cover 20 (received < i + p) "足りない" $
                                case result of
                                    Left problem -> problem === MoreThanOwed (i + p) received .&&. received > i + p
                                    Right split ->
                                        let
                                            to purpose = sum [n | (q, n) <- split, q == purpose]
                                        in
                                            (to Interest + to Principal === received)
                                                .&&. (to Interest === min received i)
        it "順序の規則が元本を先にするなら、そのとおりに充てる（順序を決め打ちしない）" $
            splitInOrder (Principal :| [Interest]) (Owed 100 1000) 1050
                `shouldBe` Right [(Principal, 1000), (Interest, 50)]

    describe "FR-SCH-007 PS5 予定から作る仕訳の候補" $ do
        let
            context = contextWith []
            draft ledger entry candidate = do
                state <- either (Left . map CandidateContractError) Right (contractsAfter context [])
                draftPayment context ledger entry candidate state
            after' :: LedgerState -> Maybe JournalEntry -> LedgerState
            after' ledger = maybe ledger (Journal.applyEvent ledger . JournalDrafted)
        it "元本と利息を分けた下書きと対応付けを作り、由来に契約と回を残す" $ do
            let
                made = draft emptyLedger first payment
            entry <- expectJust "draft" (draftOf made)
            figures entry `shouldBe` [(Credit, 2800), (Credit, 250000), (Debit, 252800)]
            map lineAccount (journalLines entry) `shouldBe` [aid 20, aid 30, aid 10]
            origin entry `shouldBe` FromSchedule contract (PlannedPayment (Installment 1))
            entryKind entry `shouldBe` Regular
            fmap (map basisOf . snd) made `shouldBe` Right [Just AgreedInContract]
        it "借入の返済は、借入金と支払利息の借方に立てる" $ do
            let
                state =
                    foldl'
                        applyEvent
                        emptyContracts
                        [ContractRegistered contract content, ContractTermsAgreed contract loan {side = Borrowed}]
            entry <- expectJust "draft" (draftOf (draftPayment context emptyLedger first payment state))
            figures entry `shouldBe` [(Debit, 2800), (Debit, 250000), (Credit, 252800)]
        it "足りない額は法令の順序で分け、根拠に規則の版を残す" $ do
            let
                made = draft emptyLedger first payment {paymentSplit = InStatutoryOrder (pos 100000)}
            fmap figures (draftOf made) `shouldBe` Just [(Credit, 2800), (Credit, 97200), (Debit, 100000)]
            fmap (map basisOf . snd) made `shouldBe` Right [Just (StatutoryOrder orderRule)]
        it "予定より多い額は、内訳が決まらないので断る" $
            draft emptyLedger first payment {paymentSplit = InStatutoryOrder (pos 252801)}
                `shouldBe` Left [CandidateContractError (SettlementRejected (MoreThanOwed 252800 252801))]
        it "遅延損害金などの費用は、内訳と科目を示して加えられる。科目がなければ断る" $ do
            let
                withFees =
                    payment {
                        paymentSplit =
                            Stated ((Fees, pos 500) :| [(Interest, pos 2800), (Principal, pos 250000)]) ByContract
                        }
            draft emptyLedger first withFees
                `shouldBe` Left [CandidateContractError (SettlementRejected (NoAccountFor Fees))]
            fmap
                figures
                ( draftOf
                    ( draft
                        emptyLedger
                        first
                        withFees {paymentAccounts = Map.insert Fees (aid 40) (paymentAccounts payment)}
                    )
                )
                `shouldBe` Just [(Credit, 500), (Credit, 2800), (Credit, 250000), (Debit, 253300)]
        it "同じ回の下書きがあれば、二つ目を作らない。別の回は作れる" $ do
            let
                ledger = after' emptyLedger (draftOf (draft emptyLedger first payment))
            draft ledger second payment
                `shouldBe` Left
                    [ CandidateContractError
                        (SettlementRejected (CandidateAlreadyMade (PlannedPayment (Installment 1)) first))
                    ]
            shouldAccept (draft ledger second payment {paymentLine = Installment 2})
        it "捨てた下書きの対応付けは数えず、同じ回をもう一度作れる" $ do
            let
                lost =
                    SettlementAssigned
                        contract
                        (Settlement (Installment 1) first (SettlementPart Principal 1 (pos 250000) :| []) AgreedInContract)
            state <- expectRight "state" (contractsAfter context [])
            shouldAccept (draftPayment context emptyLedger second payment (applyEvent state lost))
        it "確定を待つ下書きが全額を充てていれば、払う額は残っていない" $ do
            let
                pending = contextWith [(first, (receipt (day 2027 2 28) 2800 250000) {journalStanding = StandsAsDraft})]
            state <-
                expectRight
                    "state"
                    (contractsAfter pending [AssignSettlement contract (Installment 1) first Nothing ByContract])
            draftPayment pending emptyLedger second payment state
                `shouldBe` Left [CandidateContractError (SettlementRejected (NothingOwed (Installment 1)))]

    describe "6.34.4 利息の見越しと繰延べ" $ do
        let
            advance = loan {interest = (interest loan) {timing = InAdvance}}
            counting ends = loan {interest = (interest loan) {dayCount = Daily Over365 ends CountToOriginalDate}}
        it "後払いは、前の期日からその日までに発生した利息" $ do
            accrued loan (day 2027 2 10) `shouldBe` Right (Just (Accrued, 1000))
            accrued loan (day 2027 3 15) `shouldBe` Right (Just (Accrued, 1125))
        it "期日の利息はその日に払うものなので、見越しは残らない（期日の前日・当日・翌日）" $
            traverse (accrued loan) [day 2027 2 27, day 2027 2 28, day 2027 3 1]
                `shouldBe` Right [Just (Accrued, 2700), Just (Accrued, 0), Just (Accrued, 75)]
        it "初日を数える約束なら、その日までに過ぎた日数をすべて数える" $
            map
                (`accrued` day 2027 2 10)
                [counting ExcludeLastDay, counting IncludeBothDays, counting ExcludeBothDays]
                `shouldBe` [Right (Just (Accrued, 1100)), Right (Just (Accrued, 1100)), Right (Just (Accrued, 1000))]
        it "先払いは、払った利息のうちまだ過ぎていない分" $
            accrued advance (day 2027 2 10) `shouldBe` Right (Just (Unexpired (yen 2800), 1800))
        it "元本の始まる前と、返し終えた後は何もない" $
            traverse (accrued loan) [day 2027 1 30, day 2027 5 31, day 2027 6 1]
                `shouldBe` Right [Nothing, Nothing, Nothing]
        it "PS4 期間の途中の額は日とともに減らず、期日に払う利息を超えない" $
            forAll (elements [minBound .. maxBound]) $ \ends ->
                forAll (choose (0, 26)) $ \n ->
                    let
                        at k = fmap (fmap snd) (accrued (counting ends) (addDays k (day 2027 1 31)))
                        whole =
                            fmap (map (minor . interestAmount) . take 1) (deriveSchedule (const (Just True)) (counting ends) [])
                    in
                        case (at n, at (n + 1), whole) of
                            (Right (Just a), Right (Just b), Right [c]) -> counterexample (show (a, b, c)) (a <= b && b <= c)
                            other -> counterexample (show other) False
        it "見越しの下書きは決算整理で、取り崩す日の予定を持てる" $ do
            let
                candidate =
                    InterestCandidate {
                        interestContract = contract
                        , interestThrough = day 2027 3 15
                        , interestAccount = aid 20
                        , interestBalanceAccount = aid 50
                        , interestReverseOn = Just (day 2027 3 16)
                        , interestDescription = "未収利息"
                        }
                context = contextWith []
                drafted ledger entry terms c =
                    draftInterest
                        context
                        ledger
                        entry
                        c
                        ( foldl'
                            applyEvent
                            emptyContracts
                            [ContractRegistered contract content, ContractTermsAgreed contract terms]
                        )
                entryOf = draftOf . fmap (,())
            entry <- expectJust "accrual" (entryOf (drafted emptyLedger first loan candidate))
            entryKind entry `shouldBe` ClosingAdjustment
            [(lineAccount l, lineSide l) | l <- journalLines entry]
                `shouldBe` [(aid 50, Debit), (aid 20, Credit)]
            figures entry `shouldBe` [(Debit, 1125), (Credit, 1125)]
            reversalPlan entry `shouldBe` Just (ReversalPlan (day 2027 3 16))
            fmap (map lineAccount . journalLines) (entryOf (drafted emptyLedger first advance candidate))
                `shouldBe` Just [aid 20, aid 50]
            drafted (Journal.applyEvent emptyLedger (JournalDrafted entry)) second loan candidate
                `shouldBe` Left
                    [ CandidateContractError
                        (SettlementRejected (CandidateAlreadyMade (InterestThrough (day 2027 3 15)) first))
                    ]
            drafted emptyLedger first loan candidate {interestThrough = day 2027 2 28}
                `shouldBe` Left [CandidateContractError (SettlementRejected (NoInterestToAccrue (day 2027 2 28)))]

    describe "対応付けに使う仕訳の今の姿" $
        it "下書きは確定するまで実績ではなく、確定・取消で変わる" $ do
            let
                input =
                    DraftInput {
                        diKind = Regular
                        , diDate = day 2027 2 28
                        , diDescription = ""
                        , diLines =
                            [ LineInput (aid 10) Nothing Debit (pos 5) Nothing Nothing Nothing Nothing emptyLineTags
                            , LineInput (aid 30) Nothing Credit (pos 5) Nothing Nothing Nothing Nothing emptyLineTags
                            ]
                        , diOrigin = Manual why
                        , diPostingKey = Nothing
                        , diReversal = Nothing
                        }
            entry <- expectRight "draft" (createDraftEntry first input)
            let
                drafted = Journal.applyEvent emptyLedger (JournalDrafted entry)
            fmap journalStanding (settlingJournalIn drafted first) `shouldBe` Just StandsAsDraft
            fmap journalAmounts (settlingJournalIn drafted first)
                `shouldBe` Just (Map.fromList [(1, (Debit, pos 5)), (2, (Credit, pos 5))])
            fmap
                journalStanding
                (settlingJournalIn (Journal.applyEvent drafted (JournalPosted first mempty)) first)
                `shouldBe` Just StandsPosted
            settlingJournalIn drafted second `shouldBe` Nothing
    where
        basisOf = \case
            SettlementAssigned _ s -> Just (settlementBasis s)
            _ -> Nothing
