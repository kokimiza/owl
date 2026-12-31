-- | 届いた判断と方針の記録（eyrie の設計書 8.4「会計方針の採用」）。
module Domain.Book.Step.JudgementSpec (spec) where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Authority.Speaker (Speaker (SaidToBe))
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Book.Step
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Ledger.Journal (LineInput (..))
import Domain.Management.Tags (LineTags (..), emptyLineTags)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Management qualified as Management
import Domain.Master.Office qualified as Office
import Domain.Policy qualified as Policy


spec :: Spec
spec = describe "step for judgements" $ do
    created <- runIO bookCreated
    let
        start = nothingJudged {judgedBook = created}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        base = unjudged (decided start [recordFact 50]) start
        both = outcomeIn [1] base
        on = decided
        adopt = adoptFrom
        lines' amount = line cash Debit amount :| [line owed Credit amount]
        line account side amount = LineInput account Nothing side (pos amount) Nothing Nothing Nothing Nothing emptyLineTags
        posting = decisionInput (Decision.Postings (lines' 100) Nothing)
        nothing =
            (decisionInput (Decision.NoPosting (Just "引渡し時"))) {
                Decision.inputKind = Decision.NonRecognition
                , Decision.inputTreatment = Policy.NoEntry
                }
        target entry post = Decision.JournalTarget (mkId entry) Journal.Regular "仕入" post Nothing [] Nothing
        propose n content = WriteDecision (Decision.ProposeDecision (mkId n) content)
        confirm n entry = WriteDecision (Decision.ConfirmDecision (mkId n) (Just (target entry False)))
        record n content entry = WriteDecision (Decision.RecordDecision (mkId n) content entry)

    it "predicts exactly the serial state of a purchase, including writers, order and redactable slots" do
        let
            at = Standpoint (1 :: Int) (const False) (SaidToBe "owner") checkedNow (bookkeeping 1 start) (mkId 1)
            slots = [(0, 0, "description")]
            events = on start [recordFact 50, record 60 posting (Just (target 70 True))]
        accepted <- expectRight "a purchase" (stepWithRedactableSlots slots at events start)
        predictPosting slots at events start `shouldBe` Just accepted
        predictPosting slots at (take 1 events) start `shouldBe` Nothing
        predictPosting slots at (on start [adopt (day 2027 2 1)]) start `shouldBe` Nothing
    describe "方針の採用と判断" $ do
        proposed <- runIO (expectRight "a proposal" (put base (2, [1], on base [propose 60 posting])))
        drafted <-
            runIO (expectRight "a confirmed decision" (put proposed (3, [1, 2], on proposed [confirm 60 70])))
        it
            "asks when a policy in force on the day of a confirmed decision is adopted beside it, whether it posts or not"
            $ do
                let
                    beside date events = both (on base [adopt date]) events
                for_ [(day 2027 2 9, Chosen), (day 2027 2 10, Chosen), (day 2027 2 11, Together)] \(date, expected) -> do
                    beside date (on base [record 61 posting (Just (target 71 True))]) `shouldBe` Right expected
                    beside date (on base [record 61 nothing Nothing]) `shouldBe` Right expected
                    outcomeIn [1, 2] proposed (on proposed [adopt date]) (on proposed [confirm 60 70])
                        `shouldBe` Right expected
        it "takes a proposal beside a policy, but it cannot be confirmed any more" $ do
            let
                x = (2, [1], on base [propose 61 posting])
                y = (3, [1], on base [adopt (day 2027 2 1)])
            for_ [[x, y], [y, x]] \order ->
                fmap (length . Decision.allDecisions . bookDecisions . judgedBook) <$> ordersOf base [order]
                    `shouldBe` [Right 1]
            for_ (ordersOf base [[x, y], [y, x]]) \reached ->
                either (const []) (\j -> [() | Right _ <- [decide (confirm 61 71) (judgedBook j)]]) reached
                    `shouldBe` []
        it "asks when a policy is adopted beside the posting of a draft made earlier" $
            for_ [(day 2027 2 10, Chosen), (day 2027 2 11, Together)] \(date, expected) ->
                outcomeIn
                    [1, 2, 3]
                    drafted
                    (on drafted [adopt date])
                    (on drafted [WriteJournal (Journal.Post (mkId 70) [])])
                    `shouldBe` Right expected
        it "takes a posting by someone who adopted the policy first, and keeps the version they saw" $ do
            after' <- expectRight "a policy" (put drafted (4, [1, 2, 3], on drafted [adopt (day 2027 2 1)]))
            let
                posting' = on after' [WriteJournal (Journal.Post (mkId 70) [])]
            [seen | JournalEvent (Journal.JournalPosted _ seen) <- posting']
                `shouldBe` [Map.singleton (mkId 60) (Just (PolicyRef Policy.defaultPolicyId 2))]
            put after' (5, [1, 2, 3, 4], posting') `shouldSatisfy` taken
        it "refuses a posting that names another policy than the one in force" $
            put
                drafted
                ( 4
                , [1, 2, 3]
                ,
                    [ JournalEvent
                        ( Journal.JournalPosted
                            (mkId 70)
                            (Map.singleton (mkId 60) (Just (PolicyRef Policy.defaultPolicyId 2)))
                        )
                    ]
                )
                `shouldSatisfy` refusedOtherwise
        it "asks when two policies are adopted, and takes the same one once" $ do
            both (on base [adopt (day 2027 3 1)]) (on base [adopt (day 2027 4 1)]) `shouldBe` Right Chosen
            both (on base [adopt (day 2027 3 1)]) (on base [adopt (day 2027 3 1)]) `shouldBe` Right Together
        it "asks when a month is closed beside a policy in force from that month" $ do
            let
                closing = on start [closeMonth emptyCheckInputs 80 "2027-01" created]
            for_ [(day 2027 1 20, Chosen), (day 2027 2 1, Together)] \(date, expected) ->
                outcomeIn [] start closing (on start [adopt date]) `shouldBe` Right expected
        it "refuses a proposal that names a policy nobody adopted" $ do
            let
                elsewhere = unjudged (on base [adopt (day 2027 2 1)]) base
            put base (2, [1], on elsewhere [propose 61 posting]) `shouldSatisfy` notAllowed
        it "refuses a proposal that names a policy not yet in force on its day" $ do
            let
                adopted date = unjudged (on base [adopt date]) base
                record' = on (adopted (day 2027 2 1)) [propose 61 posting]
            put (adopted (day 2027 2 1)) (2, [1], record') `shouldSatisfy` taken
            put (adopted (day 2027 2 11)) (2, [1], record') `shouldSatisfy` notAllowed

    describe "判断" $ do
        proposed <-
            runIO
                (expectRight "a proposal" (put base (2, [1], on base [propose 60 posting, propose 62 nothing])))
        let
            beside = outcomeIn [1, 2] proposed
        it "asks when a decision is confirmed with two entries, or confirmed and withdrawn" $ do
            beside (on proposed [confirm 60 70]) (on proposed [confirm 60 71]) `shouldBe` Right Chosen
            beside
                (on proposed [confirm 60 70])
                (on proposed [WriteDecision (Decision.WithdrawProposal (mkId 60) why)])
                `shouldBe` Right Chosen
        it "tells that the decision was overwritten when its other confirmation was unknown" $ do
            reached <- expectRight "one confirmation" (put proposed (3, [1, 2], on proposed [confirm 60 70]))
            void (put reached (4, [1, 2], on proposed [confirm 60 71]))
                `shouldBe` Left (OverwritesUnknown (DecisionCell (mkId 60)))
        it "takes the same withdrawal once" $ do
            let
                withdrawal = on proposed [WriteDecision (Decision.WithdrawProposal (mkId 60) why)]
            beside withdrawal withdrawal `shouldBe` Right Together
        it "takes the same confirmation once, but asks when a person worded its entry" $ do
            let
                quiet = WriteDecision (Decision.ConfirmDecision (mkId 62) Nothing)
            beside (on proposed [quiet]) (on proposed [quiet]) `shouldBe` Right Together
            beside (on proposed [confirm 60 70]) (on proposed [confirm 60 70]) `shouldBe` Right Chosen
        it "takes a revision or a retraction of the fact beside a decision on it" $
            for_
                [ Fact.ReviseFact
                    (Fact.KnowledgeInput (day 2027 2 20) Nothing)
                    (mkId 50)
                    Fact.CorrectsRecord
                    (factOf 200)
                    why
                , Fact.RetractFact (Fact.KnowledgeInput (day 2027 2 20) Nothing) (mkId 50) why
                ]
                \change -> do
                    let
                        changed = unjudged (on proposed [WriteFact change]) proposed
                    put changed (3, [1, 2], on proposed [record 61 posting (Just (target 71 True))])
                        `shouldSatisfy` taken
                    put changed (3, [1, 2], on proposed [confirm 60 70]) `shouldSatisfy` taken
        it "refuses a decision on a fact that nobody recorded, or nobody confirmed" $ do
            let
                unconfirmed =
                    WriteFact
                        ( Fact.RecordFact
                            (Fact.KnowledgeInput (day 2027 2 10) Nothing)
                            (mkId 50)
                            Fact.AsDraft
                            (Fact.Manual why)
                            (factOf 100)
                        )
            put start (1, [], on base [propose 61 posting]) `shouldSatisfy` notAllowed
            put (unjudged (on start [unconfirmed]) start) (1, [], on base [propose 61 posting])
                `shouldSatisfy` notAllowed
        it "refuses a decision on an amount of the fact that nobody recorded" $ do
            let
                revised =
                    unjudged
                        ( on
                            base
                            [ WriteFact
                                ( Fact.ReviseFact
                                    (Fact.KnowledgeInput (day 2027 2 20) Nothing)
                                    (mkId 50)
                                    Fact.CorrectsRecord
                                    (factOf 200)
                                    why
                                )
                            ]
                        )
                        base
            put base (2, [1], on revised [propose 61 posting]) `shouldSatisfy` notAllowed
        it "does not judge yet the entry of an asset, whose posting key says what it is for" $ do
            let
                keyed =
                    Decision.RecordDecision
                        (mkId 61)
                        posting
                        (Just (target 71 False) {Decision.targetPostingKey = Just (Journal.PostingKey "depreciation")})
            put base (2, [1], on base [WriteDecision keyed])
                `shouldSatisfy` (\case Left (NotJudged _) -> True; _ -> False)
        it "refuses a confirmation without its entry, or with other amounts" $ do
            let
                right = on proposed [confirm 60 70]
                wrong =
                    on
                        base
                        [record 60 (decisionInput (Decision.Postings (lines' 999) Nothing)) (Just (target 70 False))]
                entryOnly = [e | e@(JournalEvent _) <- wrong]
            put proposed (3, [1, 2], take 1 right) `shouldSatisfy` notAllowed
            length entryOnly `shouldBe` 1
            put proposed (3, [1, 2], take 1 right <> entryOnly) `shouldSatisfy` refusedOtherwise
        it "refuses an entry of a decision that did not come with its confirmation" $
            put proposed (3, [1, 2], drop 1 (on proposed [confirm 60 70])) `shouldSatisfy` (not . taken)

    describe "判断の差し替えと訂正" $ do
        confirmed <-
            runIO
                (expectRight "a decision" (put base (2, [1], on base [record 60 posting (Just (target 70 False))])))
        let
            beside = outcomeIn [1, 2] confirmed
            revised = posting {Decision.inputChange = Just NotAnAccountingChange, Decision.inputReason = Just why}
            supersede n entry =
                WriteDecision
                    (Decision.SupersedeDecision (mkId 60) (mkId n) revised why (Just (target entry False)))
        it
            "takes a replacement, and asks when a decision is replaced twice or its draft is posted beside it"
            $ do
                put confirmed (3, [1, 2], on confirmed [supersede 61 71]) `shouldSatisfy` taken
                beside (on confirmed [supersede 61 71]) (on confirmed [supersede 62 72]) `shouldBe` Right Chosen
                beside (on confirmed [supersede 61 71]) (on confirmed [WriteJournal (Journal.Post (mkId 70) [])])
                    `shouldBe` Right Chosen
        it "tells that the decision was overwritten when its other replacement was unknown" $ do
            reached <- expectRight "a replacement" (put confirmed (3, [1, 2], on confirmed [supersede 61 71]))
            void (put reached (4, [1, 2], on confirmed [supersede 62 72]))
                `shouldBe` Left (OverwritesUnknown (DecisionCell (mkId 60)))
        it
            "C1 D3 refuses a replacement without a category of change or a reason, or of a decision not confirmed"
            $ do
                let
                    by content = on confirmed [record 61 content (Just (target 71 False))] <> [replaced]
                    replaced = DecisionEvent (Decision.DecisionSuperseded (mkId 60) (mkId 61) why)
                put confirmed (3, [1, 2], by revised) `shouldSatisfy` taken
                put confirmed (3, [1, 2], by revised {Decision.inputChange = Nothing}) `shouldSatisfy` notAllowed
                put confirmed (3, [1, 2], by revised {Decision.inputReason = Nothing}) `shouldSatisfy` notAllowed
                put base (3, [1], by revised) `shouldSatisfy` notAllowed
        it "refuses a replacement by a decision that was not made with it" $ do
            other <-
                expectRight
                    "another decision"
                    (put confirmed (3, [1, 2], on confirmed [record 61 revised (Just (target 71 False))]))
            put other (4, [1, 2, 3], [DecisionEvent (Decision.DecisionSuperseded (mkId 60) (mkId 61) why)])
                `shouldSatisfy` (not . taken)
        posted' <-
            runIO
                ( expectRight
                    "an entry"
                    (put confirmed (3, [1, 2], on confirmed (posted (mkId 90) (entryOf (day 2027 2 12) cash owed 100))))
                )
        let
            amending n entry amends amount =
                WriteDecision
                    ( Decision.RecordDecision
                        (mkId n)
                        (decisionInput (Decision.Postings (lines' amount) (Just amends))) {
                            Decision.inputChange = Just NotAnAccountingChange
                            , Decision.inputReason = Just why
                            , Decision.inputManual = True
                            , Decision.inputEffectiveOn = day 2027 2 15
                            }
                        ( Just
                            (target entry True) {
                                Decision.targetReversals = [mkId (entry + 100) | Decision.AmendsByCorrection _ <- [amends]]
                                }
                        )
                    )
            correct n entry = amending n entry (Decision.AmendsByCorrection (mkId 90))
            adjust n entry = amending n entry (Decision.AmendsByAdjustment (mkId 90))
            besides = outcomeIn [1, 2, 3] posted'
        it "K2 K5 takes a correction or an adjustment, and asks when an entry is corrected twice" $ do
            put posted' (4, [1, 2, 3], on posted' [correct 61 71 300]) `shouldSatisfy` taken
            put posted' (4, [1, 2, 3], on posted' [adjust 61 71 300]) `shouldSatisfy` taken
            besides (on posted' [correct 61 71 300]) (on posted' [correct 62 72 400]) `shouldBe` Right Chosen
            besides (on posted' [correct 61 71 300]) (on posted' [adjust 62 72 400]) `shouldBe` Right Chosen
            besides
                (on posted' [correct 61 71 300])
                (on posted' [WriteJournal (Journal.Reverse (mkId 90) (mkId 95) (day 2027 2 20) why)])
                `shouldBe` Right Chosen
        it "J9 takes a correction beside a change of the assignment of a line it reverses" $ do
            let
                office = Office.officeId <$> Office.findPrimaryOffice (bookOffices created)
                assigning =
                    [WriteManagement (Management.ReassignLineTags (mkId 90) 1 (emptyLineTags {tagOffice = office}) why)]
            besides (on posted' [correct 61 71 300]) (on posted' assigning) `shouldBe` Right Together
