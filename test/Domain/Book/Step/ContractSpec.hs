-- | 届いた契約と返済の記録（eyrie の設計書 8.4「返済の条件と記帳」「契約・期間配分・期限」）。
module Domain.Book.Step.ContractSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (addDays)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book
import Domain.Book.Step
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
import Domain.Event
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Money (RoundingMethod (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Rules (bundledRules)
import Support.Stepping
import Support.TaxpayerFixtures (rangeOf)

import Domain.Evidence qualified as Evidence
import Domain.Ledger.Journal qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Master.Counterparty qualified as Counterparty


spec :: Spec
spec = describe "step for contracts" $ do
    created <- runIO bookCreated
    jp <- runIO bundledRules
    spring <- runIO (rangeOf (day 2027 4 1) (day 2028 3 31))
    let
        lease = mkId 900
        loan = mkId 901
        supplier = mkId 60
        other = mkId 61
        money = accountOf created "1012"
        income = accountOf created "4102"
        lent = accountOf created "1022"
        contract kind name =
            ContractInput {
                contractTitle = name
                , contractKind = kind
                , contractCounterparty = Just supplier
                , contractStartsOn = day 2027 1 31
                , contractEndsOn = Nothing
                , contractRenewal = NoRenewal
                , contractNoticeDays = 0
                , contractPayment = Nothing
                , contractNote = Nothing
                }
        -- 100 万円を年 3.65%（1 日 100 円）で、月末ごとに 4 回で返す
        terms =
            FinancingTerms
                Lent
                (AtInception (day 2027 1 31) (pos 1000000))
                ((day 2027 1 31, 365 / 10000) :| [])
                (LevelPrincipal (pos 250000))
                (DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate)
                (InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down)
        empty' = nothingJudged {judgedBook = created}
        base =
            unwrap
                $ put empty' . (1,[],)
                $ decided
                    empty'
                    ( [ WriteLegalRules (LegalRule.AdoptRuleSet jp)
                      , WriteCounterparty (Counterparty.RegisterCounterparty supplier supplierInput)
                      , WriteCounterparty (Counterparty.RegisterCounterparty other supplierInput)
                      ]
                        <> map
                            WriteContract
                            [ RegisterContract lease (contract LeaseContract "事務所")
                            , RegisterContract loan (contract LoanContract "貸付")
                            , AgreeTerms loan terms
                            ]
                    )
        by = decided
        write = map WriteContract
        beside x y = outcomeIn [1] base (by base x) (by base y)
        besideContracts x y = beside (write x) (write y)
        forged = put base . (9,[1],)
        renamed name = ChangeContract lease (contract LeaseContract name)
        ended date = TerminateContract lease date
        payment entry on split =
            DraftSchedulePayment
                entry
                PaymentCandidate {
                    paymentContract = loan
                    , paymentLine = Installment 1
                    , paymentOn = on
                    , paymentMoney = money
                    , paymentAccounts = Map.fromList [(Interest, income), (Principal, lent)]
                    , paymentSplit = split
                    , paymentDescription = "返済"
                    }
        paid n = payment (mkId n) (day 2027 2 28)
        partly n = paid n (Stated ((Principal, pos 100000) :| []) ByContract)
        accrued entry on =
            DraftScheduleInterest
                entry
                InterestCandidate {
                    interestContract = loan
                    , interestThrough = on
                    , interestAccount = income
                    , interestBalanceAccount = lent
                    , interestReverseOn = Nothing
                    , interestDescription = "利息の見越し"
                    }
        cheaper on = AmendTerms loan on (ChangeRate (1 / 100))
        prepaid on amount =
            RecordPrepayment loan on (Prepayment (pos amount) KeepPayment PayWithPrepayment)

    describe "契約の内容と解約" $ do
        it "asks when one contract is changed in two ways, and takes the same change once" $ do
            besideContracts [renamed "甲" why] [renamed "乙" why] `shouldBe` Right Chosen
            besideContracts [renamed "甲" why] [renamed "甲" (reason "別の理由")] `shouldBe` Right Chosen
            besideContracts [renamed "甲" why] [renamed "甲" why] `shouldBe` Right Together
        it "takes a change beside a termination, unless the new start is not before the end" $ do
            let
                later = (contract LeaseContract "事務所") {contractStartsOn = day 2027 6 1}
            besideContracts [renamed "甲" why] [ended (day 2027 5 31) why] `shouldBe` Right Together
            besideContracts [ChangeContract lease later why] [ended (day 2027 5 31) why] `shouldBe` Right Chosen
        it "asks when a contract is terminated in two ways, and takes the same termination once" $ do
            besideContracts [ended (day 2027 5 31) why] [ended (day 2027 6 30) why] `shouldBe` Right Chosen
            besideContracts [ended (day 2027 5 31) why] [ended (day 2027 5 31) why] `shouldBe` Right Together
        it "takes work on separate contracts together" $
            besideContracts [renamed "甲" why] [cheaper (day 2027 3 1) why] `shouldBe` Right Together
        it "refuses a change of a contract that is not registered" $
            forged [ContractEvent (ContractChanged (mkId 999) (contract LeaseContract "甲") why)]
                `shouldSatisfy` notAllowed

    describe "期間配分" $ do
        let
            apportion n = ApportionAmount lease (ApportionmentTerms PaidInAdvance (pos n) spring ByCalendarMonth Down)
            registered = by base (write [apportion 120000])
            with = unwrap (put base (2, [1], registered))
            next x y = outcomeIn [1, 2] with (by with (write x)) (by with (write y))
            stop = EndApportionment lease 1 (day 2027 12 31) (yen 0)
        it "takes the same apportionment once" $
            besideContracts [apportion 120000] [apportion 120000] `shouldBe` Right Together
        it "takes an apportionment beside a termination" $
            besideContracts [apportion 120000] [ended (day 2027 3 1) why] `shouldBe` Right Together
        it "asks when it is ended and withdrawn, or ended in two ways" $ do
            next [stop why] [RetractApportionment lease 1 why] `shouldBe` Right Chosen
            next [stop why] [stop (reason "別の理由")] `shouldBe` Right Chosen
            next [stop why] [stop why] `shouldBe` Right Together

    describe "返済の条件" $ do
        it "takes the same change once, and asks when they differ" $ do
            besideContracts [cheaper (day 2027 3 1) why] [cheaper (day 2027 3 1) why] `shouldBe` Right Together
            besideContracts [cheaper (day 2027 3 1) why] [prepaid (day 2027 3 1) 100000 why]
                `shouldBe` Right Chosen
        it "does not record the same change twice in a row" $ do
            let
                changed = unwrap (put base (2, [1], by base (write [prepaid (day 2027 3 1) 100000 why])))
            decide (WriteContract (prepaid (day 2027 3 1) 100000 why)) (judgedBook changed)
                `shouldBe` Left [BookContractError (TermsRejected (AmendmentRepeated (day 2027 3 1)))]
            decide (WriteContract (prepaid (day 2027 3 1) 100000 (reason "二度目"))) (judgedBook changed)
                `shouldSatisfy` either (const False) (const True)
        it "takes terms agreed beside a termination" $ do
            let
                bare = by base (write [RegisterContract (mkId 902) (contract LoanContract "別の貸付")])
                with = unwrap (put base (2, [1], bare))
            outcomeIn
                [1, 2]
                with
                (by with (write [AgreeTerms (mkId 902) terms]))
                (by with (write [TerminateContract (mkId 902) (day 2027 3 1) why]))
                `shouldBe` Right Together

    describe "返済の記帳" $ do
        it "takes a payment beside a change of the terms, a change of the contract and its termination" $
            for_
                [ cheaper (day 2027 2 10) why
                , prepaid (day 2027 2 10) 100000 why
                , -- 残りをすべて返したので、その回は今の予定にない
                  prepaid (day 2027 2 10) 1000000 why
                , ChangeContract loan (contract LoanContract "貸付") {contractCounterparty = Just other} why
                , TerminateContract loan (day 2027 2 10) why
                ]
                \change -> beside [paid 70 InFull] (write [change]) `shouldBe` Right Together
        it "takes a payment matched to a journal that is cancelled beside it" $ do
            let
                entry = entryOf (day 2027 2 28) money lent 100000
                written = unwrap (put base (2, [1], by base (posted (mkId 71) entry)))
                matched =
                    write
                        [ AssignSettlement
                            loan
                            (Installment 1)
                            (mkId 71)
                            (Just (SettlementPart Principal 2 (pos 100000) :| []))
                            ByContract
                        ]
                cancelled = [WriteJournal (Journal.Reverse (mkId 71) (mkId 72) (day 2027 2 28) why)]
            outcomeIn [1, 2] written (by written matched) (by written cancelled) `shouldBe` Right Together
        it "drafts one entry for one installment, and asks when two were drafted" $
            beside [partly 70] [partly 71] `shouldBe` Right Chosen
        it "asks when two matches together exceed the installment, and takes two that fit" $ do
            let
                receipts =
                    concat
                        [ posted (mkId n) (entryOf (day 2027 2 28) money lent amount)
                        | (n, amount) <- [(71, 100000), (72, 150000), (73, 150001)]
                        ]
                with = unwrap (put base (2, [1], by base receipts))
                matched n amount =
                    AssignSettlement
                        loan
                        (Installment 1)
                        (mkId n)
                        (Just (SettlementPart Principal 2 (pos amount) :| []))
                        ByContract
                next x y = outcomeIn [1, 2] with (by with (write [x])) (by with (write [y]))
            next (matched 71 100000) (matched 72 150000) `shouldBe` Right Together
            next (matched 71 100000) (matched 73 150001) `shouldBe` Right Chosen
            -- 一人が知っていて多く充てるのは、合意があればできる
            decide
                (WriteContract (matched 73 150001))
                (judgedBook (unwrap (put with (3, [1, 2], by with (write [matched 71 100000])))))
                `shouldSatisfy` either (const False) (const True)
        it "takes a payment in the statutory order beside a change that raises the interest" $
            beside
                [paid 70 (InStatutoryOrder (pos 50000))]
                (write [AmendTerms loan (day 2027 2 5) (ChangeRate (10 / 100)) why])
                `shouldBe` Right Together
        it "refuses a payment in the statutory order that skips the interest" $ do
            let
                order =
                    [ basis
                    | ContractEvent (SettlementAssigned _ s) <- by base [paid 70 (InStatutoryOrder (pos 50000))]
                    , basis@(StatutoryOrder _) <- [settlementBasis s]
                    ]
            length order `shouldBe` 1
            for_ order \basis ->
                forged (map (rebased basis) (by base [partly 70])) `shouldSatisfy` notAllowed
        it "refuses a drafted payment without its match, or with other amounts" $ do
            let
                events = by base [paid 70 InFull]
            length events `shouldBe` 2
            forged (take 1 events) `shouldSatisfy` refusedOtherwise
            forged (map keyless events) `shouldSatisfy` refusedOtherwise
            forged (map (lessened 1) events) `shouldSatisfy` (not . taken)
        it "asks when one match is withdrawn for two reasons" $ do
            let
                with = unwrap (put base (2, [1], by base [partly 70]))
                withdraw = WithdrawSettlement loan (Installment 1) (mkId 70)
                next x y = outcomeIn [1, 2] with (by with (write [x])) (by with (write [y]))
            next (withdraw why) (withdraw (reason "別の理由")) `shouldBe` Right Chosen
            next (withdraw why) (withdraw why) `shouldBe` Right Together

    describe "利息の見越し" $ do
        it "takes it beside a change of the terms, and refuses other amounts" $ do
            beside [accrued (mkId 70) (day 2027 2 10)] (write [cheaper (day 2027 2 5) why])
                `shouldBe` Right Together
            forged (map shifted (by base [accrued (mkId 70) (day 2027 2 10)])) `shouldSatisfy` (not . taken)
        it "refuses the amount of the old terms from a writer who knew the new ones" $ do
            let
                old = by base [accrued (mkId 70) (day 2027 2 10)]
                changed = unwrap (put base (2, [1], by base (write [cheaper (day 2027 2 5) why])))
            put changed (3, [1, 2], old) `shouldSatisfy` refusedOtherwise
            put changed (3, [1], old) `shouldSatisfy` taken

    describe "証憑の紐付けと相手方の予定表" $ do
        let
            registered =
                by
                    base
                    [WriteEvidence (Evidence.AcquireEvidence (mkId n) (fileOf n c)) | (n, c) <- [(80, 'a'), (81, 'b')]]
            with = unwrap (put base (2, [1], registered))
            next x y = outcomeIn [1, 2] with (by with (write x)) (by with (write y))
            link n = LinkContractEvidence lease (mkId n)
            stated amount =
                StateCounterpartySchedule
                    loan
                    ( CounterpartySchedule
                        (day 2027 2 1)
                        (mkId 80)
                        (StatedPayment 1 (day 2027 2 28) (yen 250000) (yen amount) Nothing :| [])
                    )
        it "takes links to two documents in either order, and the same link once" $ do
            next [link 80 why] [link 81 why] `shouldBe` Right Together
            next [link 80 why] [link 80 why] `shouldBe` Right Together
            next [link 80 why] [link 80 (reason "別の理由")] `shouldBe` Right Chosen
        it "takes the same schedule once, and asks when they differ" $ do
            next [stated 2800] [stated 2800] `shouldBe` Right Together
            next [stated 2800] [stated 2700] `shouldBe` Right Chosen
        it "asks when a schedule was received beside a change of the terms" $
            for_ [cheaper (day 2027 3 1) why, prepaid (day 2027 3 1) 100000 why] \change ->
                next [stated 2800] [change] `shouldBe` Right Chosen
        it "refuses a schedule whose evidence is not registered" $
            put base (3, [1], by with (write [stated 2800])) `shouldSatisfy` notAllowed
    where
        rebased basis = \case
            ContractEvent (SettlementAssigned i s) -> ContractEvent (SettlementAssigned i s {settlementBasis = basis})
            event -> event
        shifted = \case
            JournalEvent (Journal.JournalDrafted e) ->
                JournalEvent
                    (Journal.JournalDrafted e {Journal.accountingDate = addDays (-1) (Journal.accountingDate e)})
            event -> event
        keyless = \case
            JournalEvent (Journal.JournalDrafted e) -> JournalEvent (Journal.JournalDrafted e {Journal.postingKey = Nothing})
            event -> event
        lessened n = \case
            ContractEvent (SettlementAssigned i s) ->
                ContractEvent
                    ( SettlementAssigned
                        i
                        s {settlementParts = fmap (\part -> part {partAmount = pos n}) (settlementParts s)}
                    )
            event -> event
        fileOf n c =
            Evidence.electronicOriginal
                (mkId (n + 100))
                (assured (either (const Nothing) Just (Evidence.mkContentHash (T.replicate 64 (T.singleton c)))))
                10
                "契約書.pdf"
                (UTCTime (day 2027 2 1) 0)
                (declaredUser "owner")
                Evidence.Contract
