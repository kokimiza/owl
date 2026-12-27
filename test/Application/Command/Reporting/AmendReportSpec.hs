module Application.Command.Reporting.AmendReportSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (after, before)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Reporting.AmendReport
import Application.Port.Reporting.AmendReport
import Application.Port.Resolve.Reference
    ( displayDecisionIn
    , resolveReport
    )
import Domain.Assessment
    ( Materiality (..)
    )
import Domain.Book
    ( BookError (..)
    , BookState
    , bookDecisions
    , bookReports
    , checkBook
    , emptyCheckInputs
    )
import Domain.Reporting hiding (amendReport, approveReport, issueReport)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Money (minor)
import Query.ReportBreakdowns (noBreakdowns)
import Query.ReportLineageView
import Support.AppFixtures
import Support.IssuedReport

import Domain.Decision qualified as Decision


-- | 重要な過年度誤謬に修正再表示の版がないことの警告（CHK-CHG-01）。
statusOf :: BookState -> [CheckStatus]
statusOf state = [checkStatus r | r <- checkBook emptyCheckInputs state, checkId r == "CHK-CHG-01"]


spec :: Spec
spec = describe "FR-RPT-023〜026 FR-CHG-004 修正した報告版の確定" $ do
    it
        "FR-RPT-023 restates the issued balance sheet with the decision's period effects and keeps the issued one"
        $ do
            (state, ref, decision) <- issuedThenFound (Just Material)
            statusOf state `shouldBe` [Warning]
            original <- expectResolved (resolveReport (bookReports state) ref)
            amended <-
                expectCommitted
                    (amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (decision :| [])) Nothing []))
            let
                amendedState = committedState amended
                reports = bookReports amendedState
            restated <-
                expectResolved (resolveReport reports (responseAmendedReport (committedResponse amended)))
            case (findReport original reports, findReport restated reports, findReport original (bookReports state)) of
                (Just issued, Just new, Just previous) -> do
                    issued `shouldBe` previous
                    map (minor . figureAmount) (statementFigures (finalizedStatement new))
                        `shouldBe` zipWith
                            (+)
                            (map (minor . figureAmount) (statementFigures (finalizedStatement issued)))
                            [0, 5000, -5000]
                    reportLineage (finalizedEdition new) `shouldSatisfy` \case Restates i _ -> i == original; _ -> False
                other -> expectationFailure (show other)
            statusOf amendedState `shouldBe` [Passed]
            -- FR-RPT-026：系譜と、各表示行の As-reported・修正後・期間別影響額
            case reportLineageView noBreakdowns restated reports of
                Nothing -> expectationFailure "no lineage view"
                Just view -> do
                    lineageAncestors view `shouldBe` [original]
                    lineageAsReported view `shouldBe` Just original
                    length (lineageDecisions view) `shouldBe` 1
                    lineageIssuances view `shouldBe` []
                    [ ( minor <$> compositionAsReported c
                      , minor (compositionAmount c)
                      , map (minor . snd) (compositionEffects c)
                      )
                      | c <- lineageLines view
                      , compositionKey c == "account:2012"
                      ]
                        `shouldBe` [(Just 40000, 45000, [5000])]
            fmap lineageAsReported (reportLineageView noBreakdowns original reports) `shouldBe` Just Nothing
    it
        "rejects a restatement whose decision is not an error correction with a judged prior-period error"
        $ do
            (state, ref, _) <- issuedThenFound (Just Material)
            case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith ("DEC-unknown" :| [])) Nothing []) of
                Left (InvalidRequest _) -> pure ()
                other -> expectationFailure (show other)
            let
                ordinary =
                    [ displayDecisionIn (bookDecisions state) (Decision.decisionId d)
                    | d <- Decision.allDecisions (bookDecisions state)
                    , Decision.decisionChange d == Nothing
                    ]
            case ordinary of
                d : _ -> case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (d :| [])) Nothing []) of
                    Left (Rejected errors) -> errors `shouldSatisfy` any (\case RestatementNeedsErrorCorrection _ -> True; _ -> False)
                    other -> expectationFailure (show other)
                [] -> expectationFailure "no ordinary decision"
    it "FR-RPT-023 rejects a restatement of an error without a materiality judgement" $ do
        (state, ref, decision) <- issuedThenFound Nothing
        case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (decision :| [])) Nothing []) of
            Left (Rejected errors) -> errors `shouldSatisfy` any (\case RestatementNeedsJudgedPriorPeriodError _ -> True; _ -> False)
            other -> expectationFailure (show other)
    it "FR-RPT-025 reclassifies with a reason and rejects an empty one" $ do
        (state, ref, _) <- issuedThenFound (Just NotMaterial)
        _ <-
            expectCommitted
                (amendReport (envOn 13) state (AmendReportRequest ref (ReclassifyBecause "表示区分の見直し") Nothing []))
        case amendReport (envOn 13) state (AmendReportRequest ref (ReclassifyBecause " ") Nothing []) of
            Left (InvalidRequest _) -> pure ()
            other -> expectationFailure (show other)
    it "FR-RPT-024 rejects a retrospective application for a policy version that is not retrospective" $ do
        (state, ref, decision) <- issuedThenFound (Just Material)
        case amendReport
            (envOn 13)
            state
            (AmendReportRequest ref (ApplyRetrospectively "default" 1 (decision :| [])) Nothing []) of
            Left (Rejected errors) -> errors `shouldSatisfy` any (\case PolicyNotRetrospective _ -> True; _ -> False)
            other -> expectationFailure (show other)
