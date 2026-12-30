-- | 届いた締めの記録（eyrie の設計書 8.4「締め」「締めの再開」）。
module Domain.Book.Step.ClosingSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book
import Domain.Book.Account (AccountCommand (..), NewAccount (..))
import Domain.Book.Step
import Domain.Event
import Domain.Shared.Check (CheckStatus (Warning), checkId, mkCheckResult)
import Support.AppFixtures (bookCreated, proposed)
import Support.Fixtures
import Support.History
import Support.Stepping

import Domain.Closing qualified as Closing
import Domain.Closing.Entity qualified as Entity
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period
import Domain.Reporting qualified as Report
import Domain.Reporting.Breakdown qualified as Breakdown
import Domain.Reporting.Digest qualified as Digest
import Domain.Reporting.Figure qualified as Figure
import Domain.Reporting.State qualified as Saved
import Domain.Reporting.Statement qualified as Statement


spec :: Spec
spec = describe "step for closings" $ do
    created <- runIO bookCreated
    let
        start = nothingJudged {judgedBook = created}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        entry n date = posted (mkId n) (entryOf date cash owed (1000 + fromIntegral n))
        fact n date =
            WriteFact
                ( Fact.RecordFact
                    (Fact.KnowledgeInput date Nothing)
                    (mkId n)
                    Fact.AsConfirmed
                    (Fact.Manual why)
                    (factOn date)
                )
        january = day 2027 1 10
        february = day 2027 2 10
    -- 1 月に、転記と、判断のない事実が一つずつある
    let
        base =
            unjudged
                (decided start [fact 50 january])
                (unwrap (put start (1, [], decided start (entry 1 january))))
        both = outcomeIn [1] base
        closing n month judged = decided judged [closeMonth emptyCheckInputs n month (judgedBook judged)]
        close n = closing n "2027-01" base

    it "takes a closing with everything it found acknowledged" $
        put base (2, [1], close 11) `shouldSatisfy` either (const False) (const True)
    it "asks when something is posted or drafted in the closed month beside the closing" $ do
        both (close 11) (decided base (entry 2 january)) `shouldBe` Right Chosen
        both
            (close 11)
            (decided base [WriteJournal (Journal.CreateDraft (mkId 2) (entryOf january cash owed 5))])
            `shouldBe` Right Chosen
    it "takes later entries and changes of the accounts beside the closing" $ do
        both (close 11) (decided base (entry 2 february)) `shouldBe` Right Together
        both (close 11) (decided base [WriteAccount (RenameAccount cash "1099" "手許現金" why)])
            `shouldBe` Right Together
        both
            (close 11)
            (decided base [WriteAccount (MoveAccount cash (parentOf created (parentOf created cash)) why)])
            `shouldBe` Right Together
        both
            (close 11)
            ( decided
                base
                [ WriteAccount
                    ( AddAccount
                        (mkId 9)
                        (NewAccount "1199" "小口" (Just (parentOf created cash)) Nothing True False False False)
                    )
                ]
            )
            `shouldBe` Right Together
    it "asks when a month is closed twice" $
        both (close 11) (close 12) `shouldBe` Right Chosen
    it "compares what it found one by one, not by the number of the check" $ do
        let
            another = unjudged (decided base [fact 51 january]) base
            later = unjudged (decided base [fact 51 february]) base
        put another (2, [1], close 11) `shouldSatisfy` \case Left (MissedByClosing _) -> True; _ -> False
        put later (2, [1], close 11) `shouldSatisfy` either (const False) (const True)
    it "does not ask for what no date ties to the month, or what lies after it" $ do
        both
            (close 11)
            ( decided
                base
                [ WriteAccount
                    ( AddAccount
                        (mkId 9)
                        (NewAccount "1199" "別の口座" (Just (parentOf created cash)) Nothing True False False True)
                    )
                ]
            )
            `shouldBe` Right Together
        (withDecision, bought, decision) <- proposed
        let
            proposal = nothingJudged {judgedBook = withDecision}
            judged =
                unjudged
                    ( decided
                        proposal
                        [ confirming decision (mkId 70)
                        ]
                    )
                    proposal
            effective =
                Decision.inputEffectiveOn . Decision.decisionInput
                    <$> Decision.findDecision decision (bookDecisions withDecision)
            revised =
                unjudged
                    ( decided
                        judged
                        [ WriteFact
                            ( Fact.ReviseFact
                                (Fact.KnowledgeInput february Nothing)
                                bought
                                Fact.CorrectsRecord
                                (factOn february)
                                why
                            )
                        ]
                    )
                    judged
            stale =
                concat
                    [Decision.staleDecisions (bookFacts s) (const False) (bookDecisions s) | s <- [judgedBook revised]]
        length stale `shouldBe` 1
        effective `shouldSatisfy` maybe False (> day 2027 1 31)
        put revised (2, [], closing 11 "2027-01" judged) `shouldSatisfy` either (const False) (const True)
    it "refuses a closing whose reports are not those of the entries it knew" $
        put base (2, [1], decided start [closeMonth emptyCheckInputs 11 "2027-01" created])
            `shouldSatisfy` \case Left (DecidedOtherwise _ _) -> True; _ -> False

    it "refuses a closing whose body leaves out a check, or whose report was changed" $ do
        let
            tampered change = [changed | event <- close 11, changed <- [change event]]
            withoutChecks = \case
                ClosingEvent (Closing.PeriodClosed c) -> ClosingEvent (Closing.PeriodClosed c {Entity.completedChecks = []})
                other -> other
            withoutPreservationCheck = \case
                ClosingEvent (Closing.PeriodClosed c) ->
                    ClosingEvent
                        ( Closing.PeriodClosed
                            c {
                                Entity.completedChecks =
                                    filter ((/= "CHK-PRS-05") . checkId) (Entity.completedChecks c)
                                }
                        )
                other -> other
            alteredPreservationCheck = \case
                ClosingEvent (Closing.PeriodClosed c) ->
                    ClosingEvent
                        ( Closing.PeriodClosed
                            c {
                                Entity.completedChecks =
                                    map
                                        ( \result ->
                                            if checkId result == "CHK-PRS-05"
                                                then mkCheckResult "CHK-PRS-05" Warning []
                                                else result
                                        )
                                        (Entity.completedChecks c)
                                }
                        )
                other -> other
            approved = \case
                ReportEvent event@(Report.ReportFinalized r)
                    | [approval] <-
                        toList
                            (Report.approveReport (Report.finalizedId r) february (Report.applyEvent Report.emptyReports event))
                    , Just r' <-
                        Report.findReport
                            (Report.finalizedId r)
                            (foldl' Report.applyEvent Report.emptyReports [event, approval]) ->
                        ReportEvent (Report.ReportFinalized r')
                other -> other
            reworked change = \case
                ReportEvent (Report.ReportFinalized r) -> ReportEvent (Report.ReportFinalized (change r))
                other -> other
            redrawn change r =
                r {
                    Saved.savedStatement =
                        (Saved.savedStatement r) {
                            Statement.statementFigures = map change (Statement.statementFigures (Saved.savedStatement r))
                            }
                    }
            resealed r =
                r {
                    Saved.savedSeal =
                        (Saved.savedSeal r) {
                            Digest.sealedFigures =
                                Digest.digestFigures (Saved.savedEdition r) (Statement.statementFigures (Saved.savedStatement r))
                            }
                    }
            relabelled = redrawn \f -> f {Figure.figureLabel = "別の名前"}
            inflated = redrawn \f -> f {Figure.figureDebit = yen 999_999}
            lending r =
                r {
                    Saved.savedSeal =
                        (Saved.savedSeal r) {
                            Digest.sealedContributions =
                                Digest.sealedContributions
                                    (Digest.sealReport (Saved.savedEdition r) [] (Breakdown.breakdownOf mempty))
                            }
                    }
            isOtherwise = \case Left (DecidedOtherwise _ _) -> True; _ -> False
        for_ [relabelled, resealed . inflated, lending] \change ->
            put base (2, [1], tampered (reworked change)) `shouldSatisfy` isOtherwise
        put base (2, [1], tampered (reworked resealed)) `shouldSatisfy` either (const False) (const True)
        put base (2, [1], tampered withoutChecks) `shouldSatisfy` \case Left (MissedByClosing _) -> True; _ -> False
        put base (2, [1], tampered withoutPreservationCheck)
            `shouldSatisfy` \case Left (MissedByClosing _) -> True; _ -> False
        put base (2, [1], tampered alteredPreservationCheck)
            `shouldSatisfy` \case Left (MissedByClosing _) -> True; _ -> False
        put base (2, [1], tampered approved) `shouldSatisfy` \case Left (DecidedOtherwise _ _) -> True; _ -> False

    describe "再開" $ do
        closed <- runIO (expectRight "a closing" (put base (2, [1], close 11)))
        let
            beside = outcomeIn [1, 2] closed
            reopen r = decided closed [WriteClosing emptyCheckInputs (Closing.ReopenClose (mkId 11) (reason r))]
        it "takes the same reopening once, and asks when the reasons differ" $ do
            beside (reopen "漏れ") (reopen "漏れ") `shouldBe` Right Together
            beside (reopen "漏れ") (reopen "誤り") `shouldBe` Right Chosen
        it "asks when the next month is closed beside a reopening" $
            beside (reopen "漏れ") (closing 12 "2027-02" closed) `shouldBe` Right Chosen
        it "CL2 refuses an entry in a closed month" $
            put closed (3, [1, 2], decided base (entry 2 january)) `shouldSatisfy` \case Left (NotAllowed _) -> True; _ -> False

    describe "年度の締め" $
        it "takes the next year made by hand beside the closing that makes it" $ do
            recorded <- historyTxs <$> closingHistory
            let
                isYear = \case ClosingEvent (Closing.FiscalYearClosed _) -> True; _ -> False
                (earlier, rest) = break (any isYear . snd) recorded
                state = unjudged (concatMap (toList . snd) earlier) nothingJudged
            case rest of
                (_, events) : _ -> do
                    let
                        next = decided state [WritePeriod (Period.AddFiscalYear (day 2028 1 1) (day 2028 12 31))]
                        short = decided state [WritePeriod (Period.AddFiscalYear (day 2028 1 1) (day 2028 6 30))]
                    outcomeIn [] state (toList events) next `shouldBe` Right Together
                    outcomeIn [] state (toList events) short `shouldBe` Right Chosen
                [] -> expectationFailure "no year was closed"


factOn :: Day -> Fact.FactContent
factOn date =
    Fact.FactContent {
        Fact.kind = Fact.Sale
        , Fact.dates = Fact.FactDates date Nothing Nothing Nothing Nothing
        , Fact.description = "出来事"
        , Fact.counterparty = Nothing
        , Fact.amount = yen 1000
        , Fact.items = []
        , Fact.contract = Nothing
        }
