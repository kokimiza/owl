-- | 届いた報告の確定・承認・交付の記録（eyrie の設計書 8.4「確定した報告」）。
module Domain.Book.Step.ReportSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Assessment (Materiality (..))
import Domain.Book
import Domain.Book.Account (AccountCommand (..))
import Domain.Book.Step
import Domain.Event
import Domain.Fact (KnowledgeInput (..))
import Domain.Reporting
    ( Issuance (..)
    , IssueChannel (..)
    , ReportBasis (..)
    , ReportEdition (..)
    , ReportEvent (..)
    , ReportKind (..)
    , ReportLineage (..)
    , ReportRange (..)
    , ReportSpec (..)
    , allReports
    , approvedOn
    , finalizedId
    , findReport
    , issuances
    , originalEdition
    )
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.IssuedReport
import Support.Stepping

import Domain.Assessment qualified as Assessment
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Reporting.State qualified as Saved


spec :: Spec
spec = describe "step for reports" $ do
    created <- runIO bookCreated
    (corrected, _, _) <- runIO (issuedThenFound (Just Material))
    head' <- runIO (expectJust "the latest record" (bookHead created))
    let
        start = nothingJudged {judgedBook = created, judgedTransactions = Map.singleton head' 1}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        entry n = posted (mkId n) (entryOf (day 2027 1 10) cash owed (1000 + fromIntegral n))
        specOf kind = ReportSpec kind (AsOfDay end) PostedOnly head' 1
        finalized n = FinalizeReport (mkId n) (specOf BalanceSheet) (originalEdition BalanceSheet)
        replacing n old =
            FinalizeReport
                (mkId n)
                (specOf BalanceSheet)
                (ReportEdition "貸借対照表（差替）" [] (Replaces (mkId old) why))
        reclassified n old text = AmendReport (mkId n) (ReportEdition text [] (Reclassifies (mkId old) why))
        approve n = ApproveReport (mkId n)
        issue n to = IssueReport (mkId n) (Issuance end Submission to Nothing Nothing)
        base = unwrap (put start (1, [], decided start (entry 1)))
        withReport = unwrap (put base (2, [1], decided base [finalized 60]))
        withApproval = unwrap (put withReport (3, [1, 2], decided withReport [approve 60 end]))
        withIssue = unwrap (put withApproval (4, [1, 2, 3], decided withApproval [issue 60 "提出先"]))
        beside known judged x y = outcomeIn known judged (decided judged x) (decided judged y)
        deliveriesOf = maybe mempty Saved.deliveries . saved
        saved judged = findReport (mkId 60) (bookReports (judgedBook judged))

    describe "FR-RPT-017 確定" $ do
        it "並行した転記・科目の変更・方針の採用とは統合する" $ do
            for_ [entry 2, [WriteAccount (RenameAccount cash "1099" "手許現金" why)], [adoptFrom (day 2027 1 5)]] \other ->
                beside [1] base [finalized 60] other `shouldBe` Right Together
        it "並行した取消があっても、取消のない残高で確かめる" $ do
            let
                reversal = decided base [WriteJournal (Journal.Reverse (mkId 1) (mkId 7) (day 2027 1 20) why)]
            outcomeIn [1] base (decided base [finalized 60]) reversal `shouldBe` Right Together
        it "知っていた転記を書き落とした報告は断る" $ do
            let
                more = unwrap (put base (2, [1], decided base (entry 2)))
                report = decided base [finalized 60]
            put more (3, [1], report) `shouldSatisfy` taken
            put more (3, [1, 2], report) `shouldSatisfy` refusedOtherwise
        it "rejects a report whose basis transaction was not known to its writer" $ do
            case decided base [finalized 60] of
                [ReportEvent (ReportFinalized report)] -> do
                    let
                        unknownSpec = (specOf BalanceSheet) {reportAt = mkId 999}
                        forged = ReportEvent (ReportFinalized (report {Saved.savedSpec = unknownSpec}))
                    put base (2, [1], [forged]) `shouldSatisfy` refusedOtherwise
                _ -> expectationFailure "the valid report did not finalize"
        it "知っていた方針の版を書き落とした報告は断る" $ do
            let
                more = unwrap (put base (2, [1], decided base [adoptFrom (day 2027 1 5)]))
                report = decided base [finalized 60]
            put more (3, [1], report) `shouldSatisfy` taken
            put more (3, [1, 2], report) `shouldSatisfy` refusedOtherwise
        it "知らない転記を数えた報告と、承認や交付の付いた確定は断る" $ do
            let
                more = unwrap (put base (2, [1], decided base (entry 2)))
            put more (3, [1], decided more [finalized 60]) `shouldSatisfy` refusedOtherwise
            for_ (decided base [finalized 60]) \case
                ReportEvent (ReportFinalized r) ->
                    for_
                        [ r {Saved.approvalDate = Just end}
                        , r {Saved.deliveries = deliveriesOf withIssue}
                        , r {Saved.savedEdition = (Saved.savedEdition r) {reportTitle = "別の表題"}}
                        ]
                        \altered -> put base (2, [1], [ReportEvent (ReportFinalized altered)]) `shouldSatisfy` refusedOtherwise
                other -> expectationFailure (show other)
        it "別々の報告の確定は統合する" $
            beside
                [1]
                base
                [finalized 60]
                [FinalizeReport (mkId 61) (specOf TrialBalance) (originalEdition TrialBalance)]
                `shouldBe` Right Together

    describe "FR-RPT-019 FR-RPT-020 承認と交付" $ do
        it "同じ日の承認は一つにまとめ、違う日の承認は人が選ぶ" $ do
            beside [1, 2] withReport [approve 60 end] [approve 60 end] `shouldBe` Right Together
            beside [1, 2] withReport [approve 60 end] [approve 60 (day 2027 2 5)] `shouldBe` Right Chosen
            fmap (fmap approvedOn . saved) (Right withApproval :: Either Refusal (Judged Int))
                `shouldBe` Right (Just (Just end))
        it "承認を知っていた人の、もう一度の承認は断る" $
            put withApproval (4, [1, 2, 3], decided withReport [approve 60 end]) `shouldSatisfy` notAllowed
        it "並行した交付はすべて残し、交付した日の順に並べる" $ do
            let
                later = IssueReport (mkId 60) (Issuance (day 2027 2 3) Delivery "所有者" Nothing Nothing)
            beside [1, 2, 3] withApproval [issue 60 "提出先"] [later] `shouldBe` Right Together
            let
                reached = do
                    one <- put withApproval (4, [1, 2, 3], decided withApproval [later])
                    put one (5, [1, 2, 3], decided withApproval [issue 60 "提出先"])
            fmap (fmap (map recipient . issuances) . saved) reached `shouldBe` Right (Just ["提出先", "所有者"])
        it "承認より前の日の交付と、ない報告の承認は断る" $ do
            let
                early = ReportEvent (ReportIssued (mkId 60) (Issuance (day 2027 1 30) Delivery "所有者" Nothing Nothing))
            put withApproval (4, [1, 2, 3], [early]) `shouldSatisfy` notAllowed
            put base (2, [1], [ReportEvent (ReportApproved (mkId 60) end)]) `shouldSatisfy` notAllowed

    describe "RV4 差し替え" $ do
        it "差し替えと、承認・交付・もう一つの差し替えは、人が選ぶ" $ do
            beside [1, 2] withReport [replacing 61 60] [approve 60 end] `shouldBe` Right Chosen
            beside [1, 2, 3] withApproval [replacing 61 60] [issue 60 "提出先"] `shouldBe` Right Chosen
            beside [1, 2] withReport [replacing 61 60] [replacing 62 60] `shouldBe` Right Chosen
        it "差し替えと、並行した転記は統合する" $
            beside [1, 2] withReport [replacing 61 60] (entry 2) `shouldBe` Right Together

    describe "RV5 修正した版" $ do
        it "FR-RPT-025 並行した転記や科目の変更があっても受け取る" $
            for_ [entry 2, [WriteAccount (RenameAccount cash "1099" "手許現金" why)]] \other ->
                beside [1, 2, 3, 4] withIssue [reclassified 61 60 "組替"] other `shouldBe` Right Together
        it "交付していない報告の修正は断る" $ do
            let
                forged = decided withIssue [reclassified 61 60 "組替"]
            put withApproval (5, [1, 2, 3], forged) `shouldSatisfy` notAllowed
        it "FR-RPT-023 並行して判断や評価が差し替えられても受け取り、知っていた人の記録は断る" $ do
            let
                found = nothingJudged {judgedBook = corrected}
            issued <- lastOf "the issued report" (map finalizedId (allReports (bookReports corrected)))
            decision <-
                lastOf
                    "the correction"
                    [d | d <- Decision.allDecisions (bookDecisions corrected), isJust (Decision.decisionChange d)]
            judged <- lastOf "the judged error" (Assessment.judgedPriorPeriodErrors (bookAssessments corrected))
            assessment <-
                expectJust "the assessment" (Assessment.findAssessment judged (bookAssessments corrected))
            let
                restated =
                    decided
                        found
                        [ AmendReport
                            (mkId 61)
                            (ReportEdition "修正再表示" [] (Restates issued (Decision.decisionId decision :| [])))
                        ]
                superseded =
                    [ decided
                        found
                        [ WriteDecision
                            ( Decision.SupersedeDecision
                                (Decision.decisionId decision)
                                (mkId 90)
                                (Decision.decisionInput decision)
                                why
                                (Just (Decision.JournalTarget (mkId 95) Journal.Regular "訂正の見直し" True Nothing [] Nothing))
                            )
                        ]
                    , decided
                        found
                        [ WriteAssessment
                            (Assessment.SupersedeAssessment judged (mkId 91) (inputOf assessment) why)
                        ]
                    ]
            for_ superseded \change -> do
                outcomeIn [] found restated change `shouldBe` Right Together
                (put found (1, [], change) >>= \next -> put next (2, [1], restated)) `shouldSatisfy` notAllowed
    where
        end = day 2027 1 31
        -- 同じ内容で、評価し直す
        inputOf a = case Assessment.assessmentContent a of
            Assessment.ErrorContent subjects _ knowable obtainable misused conclusion _ ->
                assessmentInputOf
                    a
                    (Assessment.ErrorInput subjects knownThen knowable obtainable misused conclusion)
                where
                    knownThen = KnowledgeInput (Assessment.assessmentDay a) Nothing
            Assessment.MaterialityContent targets others measures factors conclusion ->
                assessmentInputOf a (Assessment.MaterialityInput targets others measures factors conclusion)
        assessmentInputOf a content =
            Assessment.AssessmentInput
                content
                (Assessment.assessmentReason a)
                (Assessment.assessmentStandards a)
                (Assessment.assessmentActor a)
                (Assessment.assessmentDay a)
