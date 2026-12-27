-- | 未処理・照合・変更の点検。
module Domain.Book.Readiness.Workflow
    ( workflowChecks
    , reconciliationChecks
    , changeChecks
    , reportChecks
    , preservationCheck
    , taxChecks
    , duplicateCheck
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Maybe (isJust)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map

import Domain.Book.PolicyReview (judgementsUnderReplacedPolicy)
import Domain.Book.Readiness.Input
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Money (minor)
import Domain.Shared.Ref

import Domain.Assessment qualified as Assessment
import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Preservation qualified as Preservation
import Domain.Preservation.Reassessment qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


workflowChecks :: DateRange -> ReadinessState -> [CheckResult]
workflowChecks range state =
    [ checkRefs
        "CHK-OBS-01"
        Warning
        (not (null observations))
        (map (RefObservation . Ingestion.observationId) outstanding)
    , checkRefs
        "CHK-OBS-02"
        Warning
        (not (null observations))
        [ RefObservation (Ingestion.observationId row)
        | row <- outstanding
        , Just _ <- [Ingestion.observationDuplicateCandidate row]
        ]
    , if null observations
        then notApplicable "CHK-OBS-03"
        else
            mkCheckResult
                "CHK-OBS-03"
                Warning
                (map (Finding . map RefObservation) (Ingestion.findDoubleIdentifications observations))
    , checkRefs
        "CHK-OBS-04"
        Warning
        (not (null observations))
        [ RefObservation (Ingestion.observationId row)
        | row <- observations
        , Just batch <- [Ingestion.findImport (Ingestion.observationBatch row) (readinessIngestion state)]
        , Ingestion.isMisread batch row
        ]
    , checkRefs
        "CHK-EVT-01"
        Warning
        (not (null facts))
        [RefFact (Fact.factId fact) | fact <- facts, Fact.factStatus fact == Fact.Draft]
    , checkRefs
        "CHK-DEC-01"
        Warning
        (not (null facts && null decisions))
        ( [ RefFact (Fact.factId fact)
          | fact <- facts
          , Fact.factStatus fact == Fact.Confirmed
          , not (any (covers fact) allDecisions)
          ]
            <> [ RefDecision (Decision.decisionId d) | d <- decisions, Decision.decisionStatus d == Decision.Proposed
               ]
        )
    , checkRefs
        "CHK-DEC-02"
        Warning
        (not (null allDecisions))
        ( nubOrd
            ( [ RefDecision i
              | (i, _) <-
                    Decision.staleDecisions
                        (readinessFacts state)
                        (Assessment.isConfirmedError (readinessAssessments state))
                        (readinessDecisions state)
              ]
                <> superseded
            )
        )
    , checkRefs
        "CHK-JNL-01"
        Error
        True
        (map (RefJournal . Journal.entryId) (inScopeEntries range Journal.findDraftEntries state))
    , checkRefs
        "CHK-POL-01"
        Info
        (not (null decisions))
        [RefDecision (Decision.decisionId d) | d <- decisions, Decision.decisionIsManual d]
    , checkRefs
        "CHK-POL-02"
        Warning
        (not (null allDecisions && null (Assessment.allAssessments (readinessAssessments state))))
        ( judgementsUnderReplacedPolicy
            (rangeEnd range)
            (readinessPolicies state)
            (readinessLedger state)
            (readinessDecisions state)
            (readinessAssessments state)
        )
    ]
    where
        facts = filter (containsDay range . Fact.factDate) (Fact.allFacts (readinessFacts state))
        allDecisions = Decision.allDecisions (readinessDecisions state)
        decisions = filter (containsDay range . Decision.inputEffectiveOn . Decision.decisionInput) allDecisions
        covers fact decision =
            Decision.decisionStatus decision == Decision.Confirmed
                && Map.member (Fact.factId fact) (Decision.decisionBasedOn decision)
        observations =
            filter
                (containsDay range . Ingestion.rowDate . Ingestion.observationNormalized)
                (Ingestion.allObservations (readinessIngestion state))
        outstanding = filter ((== Ingestion.Unresolved) . Ingestion.observationResolution) observations
        superseded =
            [ RefDecision i
            | entry <- Journal.findActiveEntries (readinessLedger state)
            , Journal.accountingDate entry <= rangeEnd range
            , i <- Journal.originDecisions (Journal.origin entry)
            , Just decision <- [Decision.findDecision i (readinessDecisions state)]
            , Decision.Superseded {} <- [Decision.decisionStatus decision]
            ]


reconciliationChecks :: DateRange -> ReadinessState -> [CheckResult]
reconciliationChecks range state =
    [ if null missing
        then checkRefs "CHK-REC-01" NotChecked (not (null accounts)) []
        else checkRefs "CHK-REC-01" NotChecked True (map RefAccount missing)
    , checkRefs
        "CHK-REC-02"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, result) <- confirmations
        , stillUnexplained rec result
        ]
    , checkRefs
        "CHK-REC-03"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, _) <- confirmations
        , Reconciliation.reconciliationId rec `elem` stale
        ]
    , checkRefs
        "CHK-REC-04"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, result) <- confirmations
        , not (null (Reconciliation.coverageGaps result))
        ]
    ]
    where
        active = Reconciliation.activeConfirmations (readinessReconciliation state)
        stale = Reconciliation.staleReconciliations (readinessLedger state) (readinessReconciliation state)
        accounts =
            [ Account.accountId account
            | account <- Account.findAllAccounts (readinessChart state)
            , Account.reconcilable account
            , Account.status account == Account.Active
            ]
        missing =
            [ account
            | account <- accounts
            , not
                ( null
                    ( Reconciliation.uncovered
                        range
                        [ Reconciliation.reconciliationCoverage rec
                        | rec <- active
                        , Reconciliation.reconciliationAccount rec == account
                        ]
                    )
                )
            ]
        confirmations =
            [ (rec, result)
            | rec <- active
            , let
                covered = Reconciliation.reconciliationCoverage rec
            , rangeStart covered <= rangeEnd range
            , rangeStart range <= rangeEnd covered
            , Reconciliation.ReconciliationConfirmedStatus _ result <- [Reconciliation.reconciliationStatus rec]
            ]
        stillUnexplained rec result =
            maybe False ((/= 0) . minor) (Reconciliation.unexplained result)
                || any
                    (\target -> target `notElem` justified)
                    ( map Left (Reconciliation.unmatchedObservations result)
                        <> map Right (Reconciliation.unmatchedLines result)
                    )
            where
                justified = map Reconciliation.justificationTarget (Reconciliation.reconciliationJustifications rec)


{- | 誤謬の評価と重要性の判断から処理を決めず、警告だけを示す（FR-CHG-004）。
期間ではなく帳簿全体の評価を対象とする。
-}
changeChecks :: ReadinessState -> [CheckResult]
changeChecks state =
    [ checkRefs
        "CHK-CHG-01"
        Warning
        applicable
        [ RefAssessment i
        | i <- Assessment.materialPriorPeriodErrors assessments
        , i `notElem` readinessRestatedErrors state
        ]
    , checkRefs
        "CHK-CHG-02"
        Warning
        applicable
        (map RefAssessment (Assessment.priorPeriodErrorsWithoutMateriality assessments))
    ]
    where
        assessments = readinessAssessments state
        applicable = not (null (Assessment.allAssessments assessments))


{- | 確定した後に、同じ範囲の帳簿の金額が変わった報告書（設計書 6.12.6）。承認・交付した数字は、人に渡したか、渡すと
決めたものなので警告にする。確定しただけのものは参考に示し、締めの承認を求めない。
-}
reportChecks :: DateRange -> ReadinessState -> [CheckResult]
reportChecks range state =
    [ reportCheck "CHK-RPT-01" Warning approved
    , reportCheck "CHK-RPT-02" Info unapproved
    ]
    where
        reportCheck key severity reports =
            checkRefs key severity (not (null reports)) (map (RefReport . Report.finalizedId) (drifted reports))
        drifted = Report.driftedReports (readinessChart state) (readinessLedger state) (readinessYears state)
        (approved, unapproved) =
            partition (isJust . Report.approvedOn) (Report.comparableReports range (readinessReports state))


{- | 成り立たなくなった保存の評価（設計書 6.20.4）。期間ではなく帳簿全体の証憑を対象とする。
時刻がなければ、照合からの日数を判断できないので、未実施とする。
-}
preservationCheck :: Maybe UTCTime -> ReadinessState -> CheckResult
preservationCheck checked state
    | null (Preservation.allComplianceAssessments preservation) = notApplicable key
    | otherwise = case checked of
        Nothing -> notChecked key
        Just at ->
            checkRefs key Warning True . map RefEvidence $
                Preservation.lapsedAssessments
                    (readinessPreservationContext state)
                    at
                    (readinessEvidence state)
                    preservation
    where
        key = "CHK-PRS-05"
        preservation = readinessPreservation state


{- | 属性の訂正や計算方式の変更で、結果が変わる方式の評価（設計書 6.18.2）と税務の判定（6.16.4）。
帳簿全体の課税期間を対象とする。
-}
taxChecks :: ReadinessState -> [CheckResult]
taxChecks state =
    [ check
        "CHK-TXP-02"
        (all (null . Taxpayer.currentMethods) taxpayer)
        (map TaxPeriodFinding (foldMap (Taxpayer.outdatedMethods (Tax.ruleSetOf context)) taxpayer))
    , check
        "CHK-TAX-01"
        (null (Tax.allTaxAssessments assessments))
        (map TaxAssessmentFinding (Tax.outdatedAssessments context assessments))
    ]
    where
        check key nothing findings
            | nothing = notApplicable key
            | otherwise = mkCheckResult key Warning findings
        context = readinessTaxContext state
        assessments = readinessTax state
        taxpayer = Taxpayer.findTaxpayer (readinessTaxpayer state)


{- | 二重の記帳の疑いがある仕訳（6.8.3）。同じ内容ごとに一件とする。1 台で記録しても、並行した記録を統合しても示す。
片方を取り消すか、別の取引だと確かめれば外れる。
-}
duplicateCheck :: DateRange -> ReadinessState -> CheckResult
duplicateCheck range state =
    checkFound (Journal.findPossibleDuplicates (readinessLedger state) entries)
    where
        entries = inScopeEntries range Journal.findActiveEntries state
        checkFound found
            | null entries = notApplicable "CHK-JNL-02"
            | otherwise = mkCheckResult "CHK-JNL-02" Warning (map (Finding . map RefJournal) found)
