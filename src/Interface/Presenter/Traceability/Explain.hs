{- | 説明系の照会の表示（@owl trace@・@owl graph@・@owl explain@、設計書 11.4・要件定義 17.4〜17.7）。

概要から詳細へ：見出し、関係の木または構成要素、由来の経路、不足している根拠の順に示す。
状態は語で示し、既出ノードと省略件数を明示する（FR-GRP-007・009）。
文言はすべて 'Interface.Catalog.Traceability.Explain' から引く（UX-019）。
-}
module Interface.Presenter.Traceability.Explain
    ( ExplainSubject (..)
    , ExplainRow (..)
    , presentExplainRows
    , presentTraceTree
    , presentEntityExplanation
    , presentBalanceExplanation
    , presentDecisionExplanation
    , presentFigureExplanation
    , presentItemExplanation
    , presentTraceError
    , displayNode
    , kindWord
    , statusWord
    , labelText
    )
where

import Data.Maybe (maybeToList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayClearingIn
    , displayCloseIn
    , displayCounterpartyIn
    , displayDecisionIn
    , displayEntryIn
    , displayEvidenceIn
    , displayFactIn
    , displayImportIn
    , displayJournalTemplateIn
    , displayLineIn
    , displayObservationIn
    , displayOfficeIn
    , displayReconciliationIn
    , displayReportIn
    , displayResourceIn
    )
import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookReconciliation
    , bookReports
    )
import Domain.Book.Account (AccountId)
import Domain.Management.Tags (Occurrence (..))
import Domain.Reporting (ReportRange (..))
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Interface.Presenter.Actor.Subject (subjectText)
import Query.ActorView (subjectView)
import Query.Explanation
import Query.Traceability

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Reporting.Statement qualified as Report


-- | 説明の画面の対象：記録か、ある日の科目の残高。
data ExplainSubject
    = RecordSubject NodeRef
    | BalanceSubject AccountId ReportRange
    deriving stock (Eq, Show)


-- | 説明の一行と、その行から進める記録。
data ExplainRow = ExplainRow {
    rowText :: Text
    , rowTarget :: Maybe NodeRef
    }
    deriving stock (Eq, Show)


-- | 説明の画面の行。関係は相手の記録へ、残高の構成要素はその明細へ進める。
presentExplainRows :: Language -> BookState -> TraceProjection -> ExplainSubject -> [ExplainRow]
presentExplainRows lang state projection = \case
    RecordSubject ref -> either failed (entityRows lang state) (explainEntity projection ref)
    BalanceSubject account range -> either failed (balanceRows lang state) (explainBalance projection account (Just range))
    where
        failed e = [plain (presentTraceError lang state e)]


plain :: Text -> ExplainRow
plain line = ExplainRow line Nothing


presentTraceTree :: Language -> BookState -> Text -> TraceTree -> [Text]
presentTraceTree lang state heading tree =
    heading : treeLines 0 tree
    where
        display = displayNode state
        treeLines depth = \case
            TraceNode summary children ->
                (indent depth <> summaryLine lang display summary)
                    : concatMap
                        ( \(edge, child) ->
                            (indent (depth + 1) <> branchText lang <> edgeLine lang display edge)
                                : treeLines (depth + 1) child
                        )
                        children
            SeenAbove ref -> [indent depth <> seenAboveText lang (display ref)]
            Truncated count -> [indent depth <> truncatedText lang count]
        indent depth = T.concat (replicate depth (indentText lang))


presentEntityExplanation :: Language -> BookState -> EntityExplanation -> [Text]
presentEntityExplanation lang state = map rowText . entityRows lang state


entityRows :: Language -> BookState -> EntityExplanation -> [ExplainRow]
entityRows lang state explanation =
    map plain [explainHeadingText lang, summaryLine lang display (entitySummary explanation)]
        <> relationSection (outgoingHeadingText lang) edgeTo (entityOutgoing explanation)
        <> relationSection (incomingHeadingText lang) edgeFrom (entityIncoming explanation)
        <> map plain (provenanceLines lang display (entityProvenance explanation))
    where
        display = displayNode state
        relationSection heading other edges =
            plain heading
                : if null edges
                    then [plain (indentText lang <> noRelationsText lang)]
                    else
                        [ ExplainRow (indentText lang <> branchText lang <> edgeLine lang display edge) (Just (other edge))
                        | edge <- edges
                        ]


presentBalanceExplanation :: Language -> BookState -> BalanceExplanation -> [Text]
presentBalanceExplanation lang state = map rowText . balanceRows lang state


balanceRows :: Language -> BookState -> BalanceExplanation -> [ExplainRow]
balanceRows lang state explanation =
    map plain header
        <> [ ExplainRow
                (indentText lang <> branchText lang <> contributionLineText contribution)
                (Just (EntityNode (RefLine (contributionLine contribution))))
           | contribution <- balanceContributions explanation
           ]
        <> map plain (gapLines lang display (balanceGaps explanation))
    where
        header =
            [ explainHeadingText lang
            , T.unwords
                [ balanceAccountCode explanation
                , balanceAccountName explanation
                , labelAmount lang (balanceAmount explanation)
                ]
            ]
                <> maybeToList (rangeText <$> balanceRange explanation)
                <> [ T.unwords [debitLabelText lang, moneyText lang (balanceDebitTotal explanation)]
                   , T.unwords [creditLabelText lang, moneyText lang (balanceCreditTotal explanation)]
                   , contributionsLabelText lang
                   ]
        rangeText = \case
            AsOfDay day -> T.unwords [asOfLabelText lang, T.show day]
            During range -> countedPeriodText lang (T.show (rangeStart range)) (T.show (rangeEnd range))
        display = displayNode state
        lineOf = displayLineIn (bookLedger state)
        contributionLineText contribution =
            T.unwords $
                [ lineOf (contributionLine contribution)
                , T.show (contributionDate contribution)
                , moneyText lang (contributionAmount contribution)
                ]
                    <> [ T.unwords [policyLabelText lang, displayPolicyRef policy]
                       | policy <- contributionPolicies contribution
                       ]
                    <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
                       | Just tx <- [contributionTx contribution]
                       ]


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
        , figureExplanationLabel explanation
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


presentTraceError :: Language -> BookState -> TraceError -> Text
presentTraceError lang state = \case
    UnknownNode ref -> unknownNodeText lang (displayNode state ref)
    InvalidGraphQuery detail -> invalidQueryText lang detail
    InvalidHistory detail -> historyInvalidText lang detail
    NotOpenItem line -> notOpenItemText lang (displayLineIn (bookLedger state) line)


-- 部品 -----------------------------------------------------------------------

labelled :: Text -> Text -> Text
labelled label value = T.unwords [label, value]


labelAmount :: Language -> Money -> Text
labelAmount lang money = T.unwords [amountLabelText lang, moneyText lang money]


summaryLine :: Language -> (NodeRef -> Text) -> NodeSummary -> Text
summaryLine lang display summary =
    T.unwords $
        [ display (summaryRef summary)
        , kindWord lang (summaryKind summary)
        , labelText lang (summaryLabel summary)
        , statusWord lang (summaryStatus summary)
        ]
            <> [moneyText lang amount | Just amount <- [summaryAmount summary]]
            <> [T.show day | Just day <- [summaryDate summary]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [summaryRecordedIn summary]
               ]
            <> map (gapWord lang display) (summaryGaps summary)


labelText :: Language -> NodeLabel -> Text
labelText lang = \case
    NamedLabel label -> label
    DecisionLabel kind treatment -> T.unwords [decisionKindText lang kind, treatmentText lang treatment]


edgeLine :: Language -> (NodeRef -> Text) -> Edge -> Text
edgeLine lang display edge =
    T.unwords $
        [ relationWord lang (edgeRelation edge)
        , display (edgeFrom edge)
        , arrowText lang
        , display (edgeTo edge)
        ]
            <> [moneyText lang amount | Just amount <- [edgeAmount edge]]
            <> [T.unwords [dateLabelText lang, T.show day] | Just day <- [edgeEffectiveOn edge]]
            <> [T.unwords [reasonLabelText lang, reasonToText reason] | Just reason <- [edgeReason edge]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeRecordedIn edge]
               ]
            <> [ T.unwords [endedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeEndedIn edge]
               ]
            <> [ T.unwords [reasonLabelText lang, reasonToText reason]
               | Just reason <- [edgeEndedReason edge]
               , not (edgeActive edge)
               ]


provenanceLines :: Language -> (NodeRef -> Text) -> Provenance -> [Text]
provenanceLines lang display result =
    [provenanceHeadingText lang]
        <> [ indentText lang <> branchText lang <> display ref
           | ref <- provenancePath result
           ]
        <> gapLines lang display (provenanceGaps result)


gapLines :: Language -> (NodeRef -> Text) -> [Gap] -> [Text]
gapLines lang display gaps =
    gapsHeadingText lang
        : if null gaps
            then [indentText lang <> noGapsText lang]
            else [indentText lang <> branchText lang <> gapWord lang display gap | gap <- gaps]


gapWord :: Language -> (NodeRef -> Text) -> Gap -> Text
gapWord lang display = \case
    NoDecision -> gapNoDecisionText lang
    RecurrenceWithoutDecision occurrence ->
        gapRecurrenceText
            lang
            (T.show (occurrenceDay occurrence))
            (displayId (occurrenceRecurring occurrence))
    ScheduleWithoutDecision contract -> gapScheduleText lang (displayId contract)
    NoFact -> gapNoFactText lang
    NoPolicy -> gapNoPolicyText lang
    NoCalculation -> gapNoCalculationText lang
    EvidenceMissing -> gapEvidenceMissingText lang
    EvidenceWaived kind reason -> gapEvidenceWaivedText lang (waiverWord lang kind) (reasonToText reason)
    EvidenceFileMissing -> gapEvidenceFileMissingText lang
    EvidenceFileAltered -> gapEvidenceFileAlteredText lang
    EvidenceNotChecked -> gapEvidenceNotCheckedText lang
    DanglingReferenceGap ref -> gapDanglingText lang (display ref)
    TxUnknown -> gapTxUnknownText lang
    UnexplainedAmount amount -> gapUnexplainedText lang (moneyText lang amount)


waiverWord :: Language -> Evidence.WaiverKind -> Text
waiverWord lang = \case
    Evidence.NotRequired -> waiverNotRequiredText lang
    Evidence.Unobtainable -> waiverUnobtainableText lang
    Evidence.NotYetObtained -> waiverNotYetObtainedText lang
    Evidence.Lost -> waiverLostText lang
    Evidence.LegalExceptionApplied _ -> waiverLegalExceptionText lang


relationWord :: Language -> RelationKind -> Text
relationWord lang = \case
    EvidencedBy -> relationEvidencedByText lang
    ObservedFrom -> relationObservedFromText lang
    Identifies -> relationIdentifiesText lang
    DuplicateOf -> relationDuplicateOfText lang
    DerivedFrom -> relationDerivedFromText lang
    Recognizes -> relationRecognizesText lang
    Measures -> relationMeasuresText lang
    Settles -> relationSettlesText lang
    Returns -> relationReturnsText lang
    Refunds -> relationRefundsText lang
    RelatedTo -> relationRelatedToText lang
    Modifies -> relationModifiesText lang
    Allocates -> relationAllocatesText lang
    Clears -> relationClearsText lang
    ReconcilesWith -> relationReconcilesWithText lang
    Reverses -> relationReversesText lang
    TakesBack -> relationTakesBackText lang
    Corrects -> relationCorrectsText lang
    Supersedes -> relationSupersedesText lang
    ContributesTo -> relationContributesToText lang
    AppliesPolicy -> relationAppliesPolicyText lang
    BelongsTo -> relationBelongsToText lang
    PostsTo -> relationPostsToText lang


kindWord :: Language -> NodeKind -> Text
kindWord lang = \case
    EvidenceNode -> kindEvidenceText lang
    ObservationNode -> kindObservationText lang
    FactNode -> kindFactText lang
    PolicyNode -> kindPolicyText lang
    AssessmentNode -> kindAssessmentText lang
    DecisionNode -> kindDecisionText lang
    JournalNode -> kindJournalText lang
    LineNode -> kindLineText lang
    ClearingNode -> kindClearingText lang
    ReconciliationNode -> kindReconciliationText lang
    ResourceNode -> kindResourceText lang
    ImportNode -> kindImportText lang
    AccountNode -> kindAccountText lang
    CloseNode -> kindCloseText lang
    ReportNode -> kindReportText lang
    FigureNodeKind -> kindFigureText lang
    OfficeNode -> kindOfficeText lang
    CounterpartyNode -> kindCounterpartyText lang
    SubaccountNode -> kindSubaccountText lang
    TemplateNode -> kindTemplateText lang


statusWord :: Language -> NodeStatus -> Text
statusWord lang = \case
    NodeActive -> statusActiveText lang
    NodeDraft -> statusDraftText lang
    NodePosted -> statusPostedText lang
    NodeCancelled reason -> T.unwords [statusCancelledText lang, reasonToText reason]
    NodeSuperseded _ reason ->
        T.unwords $ statusSupersededText lang : [reasonToText r | Just r <- [reason]]
    NodeWithdrawn reason -> T.unwords [statusWithdrawnText lang, reasonToText reason]
    NodeRetracted reason -> T.unwords [statusRetractedText lang, reasonToText reason]
    NodeReopened reason -> T.unwords [statusReopenedText lang, reasonToText reason]
    NodeInactive reason -> T.unwords [statusInactiveText lang, reasonToText reason]
    NodeMissing -> statusMissingText lang


{- | 帳簿内で一意になる表示形式（UX-014・015）。@displayNode state@ を一度作って使い回す
（種類ごとの識別子の一覧を一度だけ作る。表示する行ごとに全件を集め直さない、設計書 12.4）。
-}
displayNode :: BookState -> NodeRef -> Text
displayNode state = display
    where
        display = \case
            FigureNode ref -> T.unwords [report (figureRefReport ref), figureRefKey ref]
            TemplateNodeRef i -> displayJournalTemplateIn (bookJournalTemplates state) i
            EntityNode ref -> case ref of
                RefEvidence i -> evidence i
                RefObservation i -> observation i
                RefFact i -> fact i
                RefPolicy policy -> displayPolicyRef policy
                RefAssessment i -> assessment i
                RefDecision i -> decision i
                RefJournal i -> entry i
                RefLine line -> lineOf line
                RefClearing i -> clearing i
                RefReconciliation i -> reconciliation i
                RefResource i -> resource i
                RefImport i -> importOf i
                RefAccount i -> displayId i
                RefClose i -> close i
                RefReport i -> report i
                RefOffice i -> office i
                RefCounterparty i -> counterparty i
                RefSubaccount i -> displayId i
        report = displayReportIn (bookReports state)
        evidence = displayEvidenceIn (bookEvidence state)
        observation = displayObservationIn (bookIngestion state)
        fact = displayFactIn (bookFacts state)
        assessment = displayAssessmentIn (bookAssessments state)
        decision = displayDecisionIn (bookDecisions state)
        entry = displayEntryIn (bookLedger state)
        lineOf = displayLineIn (bookLedger state)
        clearing = displayClearingIn (bookClearing state)
        reconciliation = displayReconciliationIn (bookReconciliation state)
        resource = displayResourceIn (bookAssets state)
        importOf = displayImportIn (bookIngestion state)
        close = displayCloseIn (bookClosings state)
        office = displayOfficeIn (bookOffices state)
        counterparty = displayCounterpartyIn (bookCounterparties state)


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
