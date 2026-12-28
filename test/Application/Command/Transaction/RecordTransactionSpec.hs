-- | 単純な取引の一括記録（要件 7.1, UX-018, AC-008〜AC-010）。
module Application.Command.Transaction.RecordTransactionSpec (spec) where

import Control.Monad ((<=<))
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Application.Command.Env
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Transaction.RecordTransaction
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Application.Port.Resolve.Reference
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal
    ( EntryStatus (..)
    , Origin (..)
    , entryStatus
    , findEntry
    , findPostedEntries
    , journalLines
    , lineTags
    , origin
    )
import Domain.LegalRule (ruleRef)
import Domain.Management.Tags
    ( AppliedRate (..)
    , LineTax (..)
    , PartyRegistration (..)
    , RateBasis (..)
    , TaxTreatment (..)
    , tagTax
    )
import Domain.Master.Counterparty
    ( CounterpartyInput (..)
    , CounterpartyRole (..)
    , counterpartyContent
    , counterpartyId
    , findAllCounterparties
    , mkInvoiceRegistrationNumber
    )
import Domain.Policy (Treatment (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax.LineRateService (LineTaxInput (..))
import Support.AppFixtures
import Support.Fixtures (expectJust)
import Support.Rules (bundledRule)

import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact


spec :: Spec
spec = describe "recordTransaction" $ do
    it
        "AC-009 records a fact, a decision and a journal entry as distinct, linked records in one transaction"
        $ do
            s <- bookCreated
            c <- expectCommitted (recordTransaction (envOn 2) s purchase)
            let
                st = committedState c
                r = committedResponse c
            factRef <- expectResolved (resolveFact (bookFacts st) (responseFact r))
            decisionRef <- expectResolved (resolveDecision (bookDecisions st) (responseDecision r))
            entryRef <- expectResolved (resolveEntry (bookLedger st) (responseEntry r))
            Fact.factStatus <$> Fact.findFact factRef (bookFacts st) `shouldBe` Just Fact.Confirmed
            Decision.decisionStatus <$> Decision.findDecision decisionRef (bookDecisions st)
                `shouldBe` Just Decision.Confirmed
            origin <$> findEntry entryRef (bookLedger st) `shouldBe` Just (FromDecisions (decisionRef :| []))
            entryStatus <$> findEntry entryRef (bookLedger st) `shouldBe` Just Posted
    it "keeps the journal as a draft when posting is not requested" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        entryRef <-
            expectResolved (resolveEntry (bookLedger (committedState c)) (responseEntry (committedResponse c)))
        entryStatus <$> findEntry entryRef (bookLedger (committedState c)) `shouldBe` Just Draft
    it "the decision's subject is the recorded fact (FR-JNL-008 由来)" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            st = committedState c
        factRef <- expectResolved (resolveFact (bookFacts st) (responseFact (committedResponse c)))
        decisionRef <-
            expectResolved (resolveDecision (bookDecisions st) (responseDecision (committedResponse c)))
        Decision.inputSubjects . Decision.decisionInput
            <$> Decision.findDecision decisionRef (bookDecisions st)
            `shouldBe` Just (RefFact factRef :| [])
    it "reports every request problem at once and commits nothing" $ do
        s <- bookCreated
        requestErrors
            ( recordTransaction
                (envOn 2)
                s
                purchase {
                    rtLines = simpleLine Debit "9998" 0 :| [simpleLine Credit "9999" 0]
                    , rtRecordReason = Just ""
                    }
            )
            `shouldBe` [ UnknownAccountCode "9998"
                       , NonPositiveAmount 0
                       , UnknownAccountCode "9999"
                       , NonPositiveAmount 0
                       , EmptyReason "recordReason"
                       ]
    it "passes a domain rejection through (a date outside every fiscal year)" $ do
        s <- bookCreated
        recordTransaction (envOn 2) s purchase {rtDate = read "2028-01-05"} `shouldSatisfy` isRejected
    it "rejects posting to an aggregate account through the domain (J4)" $ do
        s <- bookCreated
        recordTransaction
            (envOn 2)
            s
            purchase {rtLines = simpleLine Debit "111" 100000 :| [simpleLine Credit "2012" 100000]}
            `shouldSatisfy` isRejected

    it "records multiple lines with tax, due date and memo, deriving the tax amount" $ do
        s <- rulesAdopted
        rule <- bundledRule "consumption-tax.rate.standard" 2
        let
            req =
                purchase {
                    rtLines =
                        (simpleLine Debit "5110" 11000) {
                            tlTax = Just (LineTaxInput StandardRated Nothing (Just True) Nothing)
                            , tlMemo = Just "消耗品"
                            }
                            :| [ (simpleLine Credit "2012" 11000) {
                                    tlDueDate = Just (read "2027-03-31")
                                    }
                               ]
                    , rtTreatment = Expense
                    }
        c <- expectCommitted (recordTransaction (envOn 2) s req)
        entryRef <-
            expectResolved
                (resolveEntry (bookLedger (committedState c)) (responseEntry (committedResponse c)))
        let
            entry = findEntry entryRef (bookLedger (committedState c))
        fmap (length . journalLines) entry `shouldBe` Just 2
        fmap (map (tagTax . lineTags) . take 1 . journalLines) entry
            `shouldBe` Just
                [ Just
                    ( LineTax
                        StandardRated
                        (Just (AppliedRate (1 / 10) (RateByRule (ruleRef rule))))
                        (Just True)
                        (Just 1000)
                        RegistrationUnconfirmed
                    )
                ]
    it "FR-RUL-001 takes the rate of the transaction date and leaves lines already recorded as they are" $ do
        s <- rulesAdopted
        let
            food date =
                purchase {
                    rtDate = date
                    , rtLines =
                        (simpleLine Debit "5110" 10800) {
                            tlTax = Just (LineTaxInput ReducedFood Nothing (Just True) Nothing)
                            }
                            :| [simpleLine Credit "2012" 10800]
                    , rtTreatment = Expense
                    }
            ratesOf state =
                [ appliedRate rate
                | e <- findPostedEntries (bookLedger state)
                , Just rate <- map (lineTaxRate <=< tagTax . lineTags) (journalLines e)
                ]
        atEight <- expectCommitted (recordTransaction (envOn 3) s (food (fromGregorian 2027 3 31)))
        ratesOf (committedState atEight) `shouldBe` [8 / 100]
        atOne <-
            expectCommitted
                (recordTransaction (envOn 4) (committedState atEight) (food (fromGregorian 2027 4 1)))
        ratesOf (committedState atOne) `shouldMatchList` [8 / 100, 1 / 100]
    it
        "FR-JNL-015 AC-122 records a taxed line while no rules are adopted, with the rate and the tax unconfirmed"
        $ do
            s <- bookCreated
            let
                taxed input =
                    purchase {
                        rtLines = (simpleLine Debit "5110" 11000) {tlTax = Just input} :| [simpleLine Credit "2012" 11000]
                        }
            unruled <-
                expectCommitted
                    (recordTransaction (envOn 2) s (taxed (LineTaxInput StandardRated Nothing (Just True) Nothing)))
            map
                (tagTax . lineTags)
                (concatMap journalLines (findPostedEntries (bookLedger (committedState unruled))))
                `shouldBe` [Just (LineTax StandardRated Nothing (Just True) Nothing RegistrationUnconfirmed), Nothing]
            requestErrors
                (recordTransaction (envOn 2) s (taxed (LineTaxInput NonTaxable (Just (1 / 10)) (Just True) Nothing)))
                `shouldBe` [TaxRateOnUntaxed (1 / 10)]
    it
        "FR-JNL-015 AC-122 copies the registration of the other party, and a new party has none on record"
        $ do
            s <- rulesAdopted
            known <-
                committedState
                    <$> expectCommitted
                        ( registerCounterparty
                            (envOn 2)
                            s
                            ( RegisterCounterpartyRequest
                                ( CounterpartyRequest
                                    "機材商事"
                                    Nothing
                                    (Just "T1234567890123")
                                    Nothing
                                    (Just (fromGregorian 2027 2 1))
                                    (Supplier :| [])
                                )
                            )
                        )
            number <- expectJust "a registration number" (mkInvoiceRegistrationNumber "T1234567890123")
            let
                bought party =
                    purchase {
                        rtCounterparty = Just party
                        , rtLines =
                            (simpleLine Debit "5110" 11000) {
                                tlTax = Just (LineTaxInput StandardRated Nothing (Just True) Nothing)
                                }
                                :| [simpleLine Credit "2012" 11000]
                        }
                registrations state =
                    [ lineTaxRegistration tax
                    | e <- findPostedEntries (bookLedger state)
                    , Just tax <- map (tagTax . lineTags) (journalLines e)
                    ]
            fromMaster <- expectCommitted (recordTransaction (envOn 3) known (bought "機材商事"))
            registrations (committedState fromMaster)
                `shouldBe` [RegistrationConfirmed number (fromGregorian 2027 2 1)]
            fromNew <- expectCommitted (recordTransaction (envOn 3) known (bought "初めての店"))
            registrations (committedState fromNew) `shouldBe` [RegistrationUnconfirmed]
    it "does not require a manual reason for a draft without evidence" $ do
        s <- bookCreated
        c <-
            expectCommitted
                (recordTransaction (envOn 2) s purchase {rtPost = False, rtRecordReason = Nothing})
        responsePosted (committedResponse c) `shouldBe` False
    it "requires a manual reason only when posting without evidence" $ do
        s <- bookCreated
        requestErrors (recordTransaction (envOn 2) s purchase {rtRecordReason = Nothing})
            `shouldBe` [EmptyReason "recordReason"]
    it "rejects clearing targets on a draft and out-of-range clearing lines" $ do
        s <- bookCreated
        requestErrors
            ( recordTransaction
                (envOn 2)
                s
                purchase {
                    rtPost = False
                    , rtClearings = [ClearingTargetRequest "2012" "JE-00000000/1" 9 100]
                    }
            )
            `shouldSatisfy` (\es -> InvalidClearingLine 9 `elem` es && ClearingRequiresPosted `elem` es)
    it "MS3 FR-MST-004 uses the counterparty named by its id instead of registering the id as a name" $ do
        s <- bookCreated
        first <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            st = committedState first
            uuidText (Id u) = UUID.toText u
            parties = findAllCounterparties (bookCounterparties st)
        party <- expectJust "登録した取引先" (listToMaybe parties)
        for_
            [ displayCounterpartyIn (bookCounterparties st) (counterpartyId party)
            , uuidText (counterpartyId party)
            ]
            \key -> do
                second <- expectCommitted (recordTransaction (envOn 3) st purchase {rtCounterparty = Just key})
                let
                    later = committedState second
                findAllCounterparties (bookCounterparties later) `shouldBe` parties
                fact <- expectResolved (resolveFact (bookFacts later) (responseFact (committedResponse second)))
                ( Fact.counterparty . Fact.revisionContent . Fact.currentRevision
                        <$> Fact.findFact fact (bookFacts later)
                    )
                    `shouldBe` Just (Just (counterpartyId party))
    it "MS3 rejects a counterparty id that is not registered, instead of registering it as a name" $ do
        s <- bookCreated
        requestErrors (recordTransaction (envOn 2) s purchase {rtCounterparty = Just "CP-0123abcd"})
            `shouldBe` [UnknownReference "CP-0123abcd"]
    it "registers a name that only resembles an id (CP-販売)" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase {rtCounterparty = Just "CP-販売"})
        map
            (counterpartyName . counterpartyContent)
            (findAllCounterparties (bookCounterparties (committedState c)))
            `shouldBe` ["CP-販売"]
    it "reports an unknown department" $ do
        s <- bookCreated
        requestErrors
            ( recordTransaction
                (envOn 2)
                s
                purchase {
                    rtLines =
                        (simpleLine Debit "5110" 100) {tlDepartment = Just "存在しない部門"}
                            :| [simpleLine Credit "1012" 100]
                    }
            )
            `shouldBe` [UnknownDepartment "存在しない部門"]
