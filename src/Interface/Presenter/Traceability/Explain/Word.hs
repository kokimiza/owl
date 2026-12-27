-- | 記録と関係の種類・状態・不足を、画面の言語の語にする（設計書 11.3）。
module Interface.Presenter.Traceability.Explain.Word
    ( labelText
    , gapWord
    , waiverWord
    , relationWord
    , kindWord
    , statusWord
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.Id (displayId)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Query.Traceability

import Domain.Evidence qualified as Evidence


labelText :: Language -> NodeLabel -> Text
labelText lang = \case
    NamedLabel label -> label
    DecisionLabel kind treatment -> T.unwords [decisionKindText lang kind, treatmentText lang treatment]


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
    ContributionsNotReproduced -> gapContributionsText lang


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
    ContractNode -> kindContractText lang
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
