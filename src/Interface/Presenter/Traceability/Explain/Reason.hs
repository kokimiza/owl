-- | 判断・報告の数字・未消込の説明（設計書 11.3）。
module Interface.Presenter.Traceability.Explain.Reason
    ( presentDecisionExplanation
    , presentFigureExplanation
    , presentItemExplanation
    , estimateLine
    , calculationLine
    , specLine
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayClearingIn
    , displayDecisionIn
    , displayEntryIn
    , displayEvidenceIn
    , displayFactIn
    , displayLineIn
    )
import Domain.Book (BookState, bookClearing, bookDecisions, bookEvidence, bookFacts, bookLedger)
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.Reporting.Figure (figureName)
import Interface.Presenter.Traceability.Explain.Display
import Interface.Presenter.Traceability.Explain.Line
import Query.ActorView (subjectView)
import Query.Explanation
import Query.Traceability

import Domain.Decision qualified as Decision
import Domain.Reporting.Statement qualified as Report


presentDecisionExplanation :: Language -> BookState -> DecisionExplanation -> [Text]
presentDecisionExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ displayDecisionIn (bookDecisions state) (decisionExplanationId explanation)
        , kindLabelText lang
        , decisionKindText lang (decisionExplanationKind explanation)
        , treatmentLabelText lang
        , treatmentText lang (decisionExplanationTreatment explanation)
        ]
    , labelled (reasonLabelText lang) reasonText
    ]
        <> [ labelled (policyLabelText lang) (displayPolicyRef policy)
           | Just policy <- [decisionExplanationPolicy explanation]
           ]
        <> [ labelled
                (subjectsLabelText lang)
                (T.unwords (map (display . EntityNode) (decisionExplanationSubjects explanation)))
           , labelled
                (factsLabelText lang)
                ( T.unwords
                    [ displayFactIn (bookFacts state) fact <> revisionSuffix revision
                    | (fact, revision) <- decisionExplanationFacts explanation
                    ]
                )
           ]
        <> [ labelled (basisLabelText lang) (T.unwords [name, value])
           | (name, value) <- decisionExplanationBasisFacts explanation
           ]
        <> [ labelled (estimatesLabelText lang) (estimateLine estimate)
           | estimate <- decisionExplanationEstimates explanation
           ]
        <> [ labelled (calculationLabelText lang) (calculationLine lang calculation)
           | Just calculation <- [decisionExplanationCalculation explanation]
           ]
        <> [ labelled
                (actorLabelText lang)
                (subjectText lang (subjectView state (decisionExplanationActor explanation)))
           , labelled (decidedOnLabelText lang) (T.show (decisionExplanationDecidedOn explanation))
           , labelled (effectiveOnLabelText lang) (T.show (decisionExplanationEffectiveOn explanation))
           , labelled (statusLabelText lang) (decisionStatusText lang (decisionExplanationStatus explanation))
           , labelled
                (journalsLabelText lang)
                (T.unwords (map (displayEntryIn (bookLedger state)) (decisionExplanationJournals explanation)))
           , labelled
                (evidenceLabelText lang)
                (T.unwords (map (displayEvidenceIn (bookEvidence state)) (decisionExplanationEvidence explanation)))
           ]
        <> [ labelled (recordedInLabelText lang) (displayId (txRefId tx))
           | Just tx <- [decisionExplanationTx explanation]
           ]
        <> gapLines lang display (decisionExplanationGaps explanation)
    where
        display = displayNode state
        revisionSuffix revision = T.concat [indentText lang, T.show revision]
        treatment = treatmentText lang (decisionExplanationTreatment explanation)
        reasonText = case decisionExplanationReason explanation of
            Decision.StatedReason reason -> reasonToText reason
            Decision.PolicyRoutine ->
                routineReasonText lang (foldMap displayPolicyRef (decisionExplanationPolicy explanation)) treatment


presentFigureExplanation :: Language -> BookState -> FigureExplanation -> [Text]
presentFigureExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ display (FigureNode (figureExplanationRef explanation))
        , figureName
            lang
            (figureRefKey (figureExplanationRef explanation))
            (figureExplanationLabel explanation)
        , moneyText lang (figureExplanationAmount explanation)
        ]
    , labelled (specLabelText lang) (specLine lang (figureExplanationSpec explanation))
    , labelled
        (policyLabelText lang)
        (T.unwords (map displayPolicyRef (figureExplanationPolicies explanation)))
    , labelled (debitLabelText lang) (moneyText lang (figureExplanationDebit explanation))
    , labelled (creditLabelText lang) (moneyText lang (figureExplanationCredit explanation))
    , contributionsLabelText lang
    ]
        <> [ indentText lang
                <> branchText lang
                <> T.unwords [lineOf line, moneyText lang amount]
           | (line, amount) <- figureExplanationContributions explanation
           ]
        <> [ labelled (effectsLabelText lang) (moneyText lang (figureExplanationEffectsTotal explanation))
           , labelled (unexplainedLabelText lang) (moneyText lang (figureExplanationUnexplained explanation))
           , labelled (childrenLabelText lang) (T.unwords (figureExplanationChildren explanation))
           ]
        <> gapLines lang display (figureExplanationGaps explanation)
    where
        display = displayNode state
        lineOf = displayLineIn (bookLedger state)


presentItemExplanation :: Language -> BookState -> ItemExplanation -> [Text]
presentItemExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ lineOf (itemLine explanation)
        , maybe
            (allRecordsText lang)
            (\day -> T.unwords [asOfLabelText lang, T.show day])
            (itemAsOf explanation)
        ]
    , labelled (originalLabelText lang) (moneyText lang (itemOriginal explanation))
    , labelled (settledLabelText lang) (moneyText lang (itemSettled explanation))
    , labelled (remainingLabelText lang) (moneyText lang (itemRemaining explanation))
    ]
        <> [ indentText lang
                <> branchText lang
                <> T.unwords
                    [ displayClearingIn (bookClearing state) (itemSettlementClearing settlement)
                    , lineOf (itemSettlementCounterpart settlement)
                    , moneyText lang (itemSettlementAmount settlement)
                    , T.show (itemSettlementAppliedOn settlement)
                    ]
           | settlement <- itemSettlements explanation <> itemWithdrawnSettlements explanation
           ]
        <> gapLines lang display (itemGaps explanation)
    where
        display = displayNode state
        lineOf = displayLineIn (bookLedger state)


estimateLine :: Decision.EstimateBasis -> Text
estimateLine estimate =
    T.unwords
        [ Decision.estimateName estimate
        , T.show (Decision.estimateValue estimate)
        , Decision.estimateUnit estimate
        , T.show (Decision.estimateEffectiveOn estimate)
        ]


calculationLine :: Language -> Decision.Calculation -> Text
calculationLine lang calculation =
    T.unwords
        ( Decision.calculationMethod calculation
            : [T.unwords [name, T.show value] | (name, value) <- Decision.calculationInputs calculation]
                <> Decision.calculationSteps calculation
                <> [moneyText lang (Decision.calculationResult calculation)]
        )


specLine :: Language -> Report.ReportSpec -> Text
specLine lang spec =
    T.unwords
        [ reportKindText lang (Report.reportKind spec)
        , reportBasisText lang (Report.reportBasis spec)
        , displayId (Report.reportAt spec)
        ]
