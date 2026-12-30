-- | 届いた評価の記録（eyrie の設計書 8.4「会計方針の採用」）。
module Domain.Book.Step.AssessmentSpec (spec) where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Domain.Book
import Domain.Book.Context (Milestone (..), affectedPeriods)
import Domain.Book.Step
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..))
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Assessment qualified as Assessment
import Domain.Assessment.Entity qualified as Entity
import Domain.Closing qualified as Closing
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report


spec :: Spec
spec = describe "step for assessments" $ do
    created <- runIO bookCreated
    let
        start = nothingJudged {judgedBook = created}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        base = unjudged (decided start [recordFact 50]) start
        on = decided
        adopt = adoptFrom
    entry <-
        runIO
            ( expectRight
                "an entry"
                (put base (2, [1], on base (posted (mkId 90) (entryOf (day 2027 1 12) cash owed 100))))
            )
    let
        assess n = WriteAssessment (Assessment.ProposeAssessment (mkId n) assessmentInput)
        settle n = WriteAssessment (Assessment.ConfirmAssessment (mkId n))
        assessmentInput = assessmentOf (RefJournal (mkId 90))
        materiality =
            Assessment.AssessmentInput
                (Assessment.MaterialityInput (mkId 40 :| []) [] [] [] Assessment.NotMaterial)
                why
                []
                (declaredUser "owner")
                (day 2027 3 1)
        assessmentOf subject =
            Assessment.AssessmentInput
                ( Assessment.ErrorInput
                    (subject :| [])
                    (Fact.KnowledgeInput (day 2027 3 1) Nothing)
                    (Assessment.Yes why)
                    (Assessment.Yes why)
                    (Assessment.Undetermined why)
                    Assessment.CurrentPeriodError
                )
                why
                []
                (declaredUser "owner")
                (day 2027 3 1)
    assessed <- runIO (expectRight "an assessment" (put entry (3, [1, 2], on entry [assess 40])))
    let
        beside = outcomeIn [1, 2, 3] assessed
    it "asks when a policy in force on the day of a confirmed assessment is adopted beside it" $
        for_ [(day 2027 2 28, Chosen), (day 2027 3 1, Chosen), (day 2027 3 2, Together)] \(date, expected) -> do
            beside (on assessed [adopt date]) (on assessed [settle 40]) `shouldBe` Right expected
            beside (on assessed [adopt date]) (on assessed [assess 41, settle 41]) `shouldBe` Right expected
    it "takes a proposed assessment beside a policy, a closing or a report" $ do
        beside (on assessed [adopt (day 2027 2 1)]) (on assessed [assess 41]) `shouldBe` Right Together
        let
            closing = on assessed [closeMonth emptyCheckInputs 80 "2027-01" (judgedBook assessed)]
            reports = [Report.finalizedId r | ReportEvent (Report.ReportFinalized r) <- closing]
        length reports `shouldBe` 3
        beside closing (on assessed [assess 41]) `shouldBe` Right Together
    it "asks when an assessment is confirmed and withdrawn, and takes the same confirmation once" $ do
        beside
            (on assessed [settle 40])
            (on assessed [WriteAssessment (Assessment.WithdrawAssessment (mkId 40) why)])
            `shouldBe` Right Chosen
        beside (on assessed [settle 40]) (on assessed [settle 40]) `shouldBe` Right Together
    it "takes the same withdrawal once" $ do
        let
            withdrawal = on assessed [WriteAssessment (Assessment.WithdrawAssessment (mkId 40) why)]
        beside withdrawal withdrawal `shouldBe` Right Together
    it "asks when an assessment is replaced beside a judgement of its materiality" $ do
        settled <- expectRight "confirmed" (put assessed (4, [1, 2, 3], on assessed [settle 40]))
        let
            material = on settled [WriteAssessment (Assessment.ProposeAssessment (mkId 42) materiality)]
            replaced =
                on
                    settled
                    [WriteAssessment (Assessment.SupersedeAssessment (mkId 40) (mkId 41) assessmentInput why)]
        outcomeIn [1, 2, 3, 4] settled replaced material `shouldBe` Right Chosen
        put assessed (4, [1, 2, 3], material) `shouldSatisfy` notAllowed
        put assessed (4, [1, 2, 3], replaced) `shouldSatisfy` notAllowed
        reached <- expectRight "a replacement" (put settled (5, [1, 2, 3, 4], replaced))
        void
            ( put
                reached
                ( 6
                , [1, 2, 3, 4]
                , on
                    settled
                    [WriteAssessment (Assessment.SupersedeAssessment (mkId 40) (mkId 43) assessmentInput why)]
                )
            )
            `shouldBe` Left (OverwritesUnknown (AssessmentCell (mkId 40)))
    it "E1 refuses a proposal whose periods, conclusion or status nobody could have recorded" $ do
        let
            forged change =
                [ AssessmentEvent (Assessment.AssessmentProposed (change a))
                | AssessmentEvent (Assessment.AssessmentProposed a) <- on entry [assess 41]
                ]
            january = Assessment.AffectedPeriod (PeriodId "2027-01") Nothing []
            february = Assessment.AffectedPeriod (PeriodId "2027-02") Nothing []
            periods found (Entity.Assessment i content because refs actor on' policy status) =
                Entity.Assessment i (withPeriods found content) because refs actor on' policy status
            withPeriods found = \case
                Assessment.ErrorContent subjects known a b c conclusion _ -> Assessment.ErrorContent subjects known a b c conclusion found
                other -> other
            concluding conclusion (Entity.Assessment i content because refs actor on' policy status) =
                Entity.Assessment i (concluded conclusion content) because refs actor on' policy status
            concluded conclusion = \case
                Assessment.ErrorContent subjects known a b c _ found -> Assessment.ErrorContent subjects known a b c conclusion found
                other -> other
            already (Entity.Assessment i content because refs actor on' policy _) =
                Entity.Assessment i content because refs actor on' policy Assessment.Confirmed
            received change = put entry (4, [1, 2], forged change)
        length (forged id) `shouldBe` 1
        received (periods [january]) `shouldSatisfy` taken
        received (periods []) `shouldSatisfy` notAllowed
        received (periods [january, february]) `shouldSatisfy` notAllowed
        received (periods [january, january]) `shouldSatisfy` notAllowed
        received (concluding Assessment.PriorPeriodError) `shouldSatisfy` notAllowed
        received already `shouldSatisfy` notAllowed
        put assessed (4, [1, 2, 3], on entry [assess 40]) `shouldSatisfy` notAllowed
    it "rejects an assessment whose knowledge date is after its recording day" $ do
        let
            future = \case
                AssessmentEvent
                    ( Assessment.AssessmentProposed
                            (Entity.Assessment i content because refs actor recorded policy status)
                        ) ->
                        [ AssessmentEvent
                            ( Assessment.AssessmentProposed
                                ( Entity.Assessment
                                    i
                                    ( case content of
                                        Assessment.ErrorContent subjects _ a b c conclusion periods ->
                                            Assessment.ErrorContent subjects (Fact.Declared (day 2027 3 3)) a b c conclusion periods
                                        other -> other
                                    )
                                    because
                                    refs
                                    actor
                                    recorded
                                    policy
                                    status
                                )
                            )
                        ]
                _ -> []
        putAt (UTCTime (day 2027 3 1) 0) entry (4, [1, 2], future (on entry [assess 41]))
            `shouldBe` Left (DatedAfterRecording (day 2027 3 3))
    it "E1 copies the stage of a report that the writer knew" $ do
        closed <-
            expectRight
                "a closing"
                (put entry (4, [1, 2], on entry [closeMonth emptyCheckInputs 80 "2027-01" (judgedBook entry)]))
        case map Report.finalizedId (Report.allReports (bookReports (judgedBook closed))) of
            report : _ -> do
                let
                    approved = unjudged (on closed [ApproveReport report (day 2027 2 10)]) closed
                    delivery = Report.Issuance (day 2027 2 11) Report.Delivery "銀行" Nothing Nothing
                    issued = unjudged (on approved [IssueReport report delivery]) approved
                    stages knew =
                        [ stage
                        | p <- affectedPeriods knew (judgedBook issued) (RefJournal (mkId 90))
                        , (i, stage) <- Assessment.reportedIn p
                        , i == report
                        ]
                stages (const True) `shouldBe` [Assessment.Issued]
                stages (/= ReportIssued report) `shouldBe` [Assessment.Approved]
                stages (`notElem` [ReportIssued report, ReportApproved report]) `shouldBe` [Assessment.Finalized]
                stages (/= ReportFinalized report) `shouldBe` []
                -- 承認済みの報告がある期間の誤りを、当期の誤謬とは結論できない
                let
                    seen = affectedPeriods (const True) (judgedBook approved) (RefJournal (mkId 90))
                    concludingWith found =
                        [ AssessmentEvent
                            (Assessment.AssessmentProposed (Entity.Assessment i content because refs actor on' policy status))
                        | AssessmentEvent
                            ( Assessment.AssessmentProposed
                                    ( Entity.Assessment
                                            i
                                            (Assessment.ErrorContent subjects known a b c _ _)
                                            because
                                            refs
                                            actor
                                            on'
                                            policy
                                            status
                                        )
                                ) <-
                            on entry [assess 41]
                        , let
                            content = Assessment.ErrorContent subjects known a b c found seen
                        ]
                put approved (5, [1, 2, 4], concludingWith Assessment.PriorPeriodError) `shouldSatisfy` taken
                put approved (5, [1, 2, 4], concludingWith Assessment.CurrentPeriodError) `shouldSatisfy` notAllowed
            [] -> expectationFailure "no report"
    it "C3 asks when a correction is confirmed beside the replacement of the error it corrects" $ do
        settled <-
            expectRight "confirmed" (put assessed (4, [1, 2, 3], on assessed [settle 40, assess 45, settle 45]))
        let
            correction =
                (decisionInput (Decision.NoPosting (Just "軽微"))) {
                    Decision.inputKind = Decision.NonRecognition
                    , Decision.inputTreatment = Policy.NoEntry
                    , Decision.inputChange = Just (ErrorCorrection (mkId 40 :| []))
                    }
            replace old =
                WriteAssessment (Assessment.SupersedeAssessment (mkId old) (mkId 41) assessmentInput why)
        proposed <-
            expectRight
                "a proposal"
                ( put
                    settled
                    (5, [1, 2, 3, 4], on settled [WriteDecision (Decision.ProposeDecision (mkId 60) correction)])
                )
        let
            confirmation = on proposed [WriteDecision (Decision.ConfirmDecision (mkId 60) Nothing)]
            meeting old = outcomeIn [1, 2, 3, 4, 5] proposed confirmation (on proposed [replace old])
        meeting 40 `shouldBe` Right Chosen
        meeting 45 `shouldBe` Right Together
        -- 事実は、訂正されても確定を受け入れる。評価だけを確かめる
        replaced <-
            expectRight "a replacement" (put proposed (6, [1, 2, 3, 4, 5], on proposed [replace 40]))
        put replaced (7, [1, 2, 3, 4, 5], confirmation) `shouldSatisfy` notAllowed
    it "asks when an assessment is replaced twice, and refuses a replacement that was not made with it" $ do
        settled <- expectRight "confirmed" (put assessed (4, [1, 2, 3], on assessed [settle 40]))
        let
            replaceBy n =
                on settled [WriteAssessment (Assessment.SupersedeAssessment (mkId 40) (mkId n) assessmentInput why)]
        put settled (5, [1, 2, 3, 4], replaceBy 41) `shouldSatisfy` taken
        outcomeIn [1, 2, 3, 4] settled (replaceBy 41) (replaceBy 42) `shouldBe` Right Chosen
        put settled (5, [1, 2, 3, 4], on settled [assess 41, settle 41]) `shouldSatisfy` taken
        other <- expectRight "another" (put settled (5, [1, 2, 3, 4], on settled [assess 41, settle 41]))
        put
            other
            (6, [1, 2, 3, 4, 5], [AssessmentEvent (Assessment.AssessmentSuperseded (mkId 40) (mkId 41) why)])
            `shouldSatisfy` (not . taken)
    it "refuses a confirmation that names another policy than the one in force" $ do
        let
            forged =
                [ AssessmentEvent
                    (Assessment.AssessmentConfirmed (mkId 40) (Just (PolicyRef Policy.defaultPolicyId 1)))
                ]
        put assessed (4, [1, 2, 3], forged) `shouldSatisfy` taken
        put (unjudged (on assessed [adopt (day 2027 2 1)]) assessed) (4, [1, 2, 3], forged)
            `shouldSatisfy` refusedOtherwise
    it "refuses a proposal that names a policy nobody adopted, or one not yet in force" $ do
        let
            under date = on (unjudged (on entry [adopt date]) entry) [assess 41]
            adopted date = unjudged (on entry [adopt date]) entry
        put entry (4, [1, 2], under (day 2027 2 1)) `shouldSatisfy` notAllowed
        put (adopted (day 2027 2 1)) (4, [1, 2], under (day 2027 2 1)) `shouldSatisfy` taken
        put (adopted (day 2027 3 2)) (4, [1, 2], under (day 2027 2 1)) `shouldSatisfy` notAllowed
    it "E1 keeps the reports and closings that the writer knew, and refuses to leave one out" $ do
        closed <-
            expectRight
                "a closing"
                (put entry (4, [1, 2], on entry [closeMonth emptyCheckInputs 80 "2027-01" (judgedBook entry)]))
        reopened <-
            expectRight
                "a reopening"
                ( put
                    closed
                    (5, [1, 2, 4], on closed [WriteClosing emptyCheckInputs (Closing.ReopenClose (mkId 80) why)])
                )
        let
            unaware = on entry [assess 41]
            aware = on closed [assess 41]
            after' = on reopened [assess 41]
        length (filter (/= unaware) [aware, after']) `shouldBe` 2
        aware `shouldNotBe` after'
        put closed (6, [1, 2], unaware) `shouldSatisfy` taken
        put closed (6, [1, 2, 4], unaware) `shouldSatisfy` notAllowed
        put closed (6, [1, 2, 4], aware) `shouldSatisfy` taken
        put closed (6, [1, 2], aware) `shouldSatisfy` notAllowed
        put reopened (6, [1, 2, 4], aware) `shouldSatisfy` taken
        put reopened (6, [1, 2, 4, 5], aware) `shouldSatisfy` notAllowed
        put reopened (6, [1, 2, 4, 5], after') `shouldSatisfy` taken
    it "takes an assessment of a fact whose day was revised beside it, but not of a day it never had" $ do
        let
            moved =
                Fact.ReviseFact
                    (Fact.KnowledgeInput (day 2027 3 20) Nothing)
                    (mkId 50)
                    Fact.CorrectsRecord
                    ((factOf 100) {Fact.dates = Fact.FactDates (day 2027 3 10) Nothing Nothing Nothing Nothing})
                    why
            revised = unjudged (on entry [WriteFact moved]) entry
            ofFact =
                on
                    entry
                    [WriteAssessment (Assessment.ProposeAssessment (mkId 41) (assessmentOf (RefFact (mkId 50))))]
            later =
                on
                    revised
                    [WriteAssessment (Assessment.ProposeAssessment (mkId 41) (assessmentOf (RefFact (mkId 50))))]
        ofFact `shouldNotBe` later
        put revised (4, [1, 2], ofFact) `shouldSatisfy` taken
        put entry (4, [1, 2], later) `shouldSatisfy` notAllowed
    it "refuses an assessment of an entry that nobody recorded" $
        put base (2, [1], on entry [assess 40]) `shouldSatisfy` notAllowed
