-- | 記録の操作の種類と、その入力。
module Interface.Cli.Operation.Type
    ( Operation (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentRequest (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentRequest (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentRequest (..))
import Application.Port.Asset.DisposeAsset (DisposeAssetRequest (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationRequest (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableRequest (..))
import Application.Port.Asset.RegisterResource (RegisterResourceRequest (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateRequest (..))
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Application.Port.Book.ChangeBookSetting (ChangeBookSettingRequest (..))
import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountRequest (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountRequest (..))
import Application.Port.Chart.MoveAccount (MoveAccountRequest (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountRequest (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountRequest (..))
import Application.Port.Chart.RenameAccount (RenameAccountRequest (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementRequest (..))
import Application.Port.Clearing.CancelClearing (CancelClearingRequest (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingRequest (..))
import Application.Port.Clearing.RecordClearing (ClearingRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Closing.CloseYear (CloseYearRequest (..))
import Application.Port.Closing.ReopenClose (ReopenCloseRequest (..))
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeRequest (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationRequest (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceRequest (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionRequest (..))
import Application.Port.Compliance.RecordPreservation (RecordPreservationRequest (..))
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationRequest (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionRequest (..))
import Application.Port.Decision.RecordDecision (RecordDecisionRequest (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalRequest (..))
import Application.Port.Evidence.ChangeEvidenceCounterparty (ChangeEvidenceCounterpartyRequest (..))
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverRequest (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceRequest (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceRequest (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceRequest (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Fact.ConfirmFact (ConfirmFactRequest (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactRequest (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactRequest (..))
import Application.Port.Fact.LinkFacts (LinkFactsRequest (..))
import Application.Port.Fact.RetractFact (RetractFactRequest (..))
import Application.Port.Fact.ReviseFact (ReviseFactRequest (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkRequest (..))
import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileRequest (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationRequest (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateRequest (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateRequest (..))
import Application.Port.Ingestion.RelinkObservation (RelinkObservationRequest (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationRequest (..))
import Application.Port.Journal.AddJournalLine (AddJournalLineRequest (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalRequest (..))
import Application.Port.Journal.EditJournalHeader (EditJournalHeaderRequest (..))
import Application.Port.Journal.EditJournalLine (EditJournalLineRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.PostValidDrafts (PostValidDraftsRequest (..))
import Application.Port.Journal.RemoveJournalLine (RemoveJournalLineRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Management.ChangeRecurringAmount (ChangeRecurringAmountRequest (..))
import Application.Port.Management.DraftDueOccurrences (DraftDueOccurrencesRequest (..))
import Application.Port.Management.DraftOccurrence (DraftOccurrenceRequest (..))
import Application.Port.Management.DraftReversal (DraftReversalRequest (..))
import Application.Port.Management.RegisterRecurring (RegisterRecurringRequest (..))
import Application.Port.Management.StopRecurring (StopRecurringRequest (..))
import Application.Port.Management.WithdrawReversal (WithdrawReversalRequest (..))
import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateRequest (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyRequest (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateRequest (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeRequest (..))
import Application.Port.Master.CloseOffice (CloseOfficeRequest (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyRequest (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateRequest (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyRequest (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateRequest (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateRequest (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeRequest (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeRequest (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionRequest (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationRequest (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceRequest (..))
import Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Application.Port.Reconciliation.StartReconciliation (StartReconciliationRequest (..))
import Application.Port.Reconciliation.UnpairItems (UnpairItemsRequest (..))
import Application.Port.Reporting.AmendReport (AmendReportRequest (..))
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport (FinalizeReportRequest (..))
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Application.Port.Tax.AssessTax (AssessTaxRequest (..))
import Application.Port.Tax.ReassessTax (ReassessTaxRequest (..))
import Application.Port.Taxpayer.CorrectPeriodProfile (CorrectPeriodProfileRequest (..))
import Application.Port.Taxpayer.RecordPeriodProfile (RecordPeriodProfileRequest (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerRequest (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod (SelectConsumptionTaxMethodRequest (..))
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


-- | 記録の操作。識別子はまだ解決していない文字列。
data Operation
    = ClosePeriodOp ClosePeriodRequest
    | CloseYearOp CloseYearRequest
    | ReopenCloseOp ReopenCloseRequest
    | AddFiscalYearOp AddFiscalYearRequest
    | RegisterResourceOp RegisterResourceRequest
    | MarkAvailableOp MarkAvailableRequest
    | EstablishValuationOp EstablishValuationRequest
    | ReviseEstimateOp ReviseEstimateRequest
    | RunDepreciationOp RunDepreciationRequest
    | DisposeAssetOp DisposeAssetRequest
    | FinalizeReportOp FinalizeReportRequest
    | ApproveReportOp ApproveReportRequest
    | IssueReportOp IssueReportRequest
    | RecordClearingOp ClearingRequest
    | CancelClearingOp CancelClearingRequest
    | CorrectClearingOp CorrectClearingRequest
    | StartReconciliationOp StartReconciliationRequest
    | PairItemsOp PairItemsRequest
    | UnpairItemsOp UnpairItemsRequest
    | JustifyDifferenceOp JustifyDifferenceRequest
    | ConfirmReconciliationOp ConfirmReconciliationRequest
    | RegisterTaxpayerOp RegisterTaxpayerRequest
    | RecordPeriodProfileOp RecordPeriodProfileRequest
    | CorrectPeriodProfileOp CorrectPeriodProfileRequest
    | SelectConsumptionTaxMethodOp SelectConsumptionTaxMethodRequest
    | AssessTaxOp AssessTaxRequest
    | ReassessTaxOp ReassessTaxRequest
    | ConfirmFactOp ConfirmFactRequest
    | DiscardDraftFactOp DiscardDraftFactRequest
    | RetractFactOp RetractFactRequest
    | LinkFactsOp LinkFactsRequest
    | RevokeFactLinkOp RevokeFactLinkRequest
    | IdentifyObservationOp IdentifyObservationRequest
    | RejectCandidateOp RejectCandidateRequest
    | MarkDuplicateOp MarkDuplicateRequest
    | IgnoreObservationOp IgnoreObservationRequest
    | UnresolveObservationOp UnresolveObservationRequest
    | LinkEvidenceOp LinkEvidenceRequest
    | UnlinkEvidenceOp UnlinkEvidenceRequest
    | SupersedeEvidenceOp SupersedeEvidenceRequest
    | WithdrawEvidenceOp WithdrawEvidenceRequest
    | WaiveEvidenceOp WaiveEvidenceRequest
    | RevokeWaiverOp RevokeWaiverRequest
    | ChangeEvidenceCounterpartyOp ChangeEvidenceCounterpartyRequest
    | CreateDraftJournalOp CreateDraftJournalRequest
    | EditJournalHeaderOp EditJournalHeaderRequest
    | AddJournalLineOp AddJournalLineRequest
    | EditJournalLineOp EditJournalLineRequest
    | RemoveJournalLineOp RemoveJournalLineRequest
    | DiscardDraftJournalOp DiscardDraftJournalRequest
    | PostJournalOp PostJournalRequest
    | ReverseJournalOp ReverseJournalRequest
    | ConfirmDecisionOp ConfirmDecisionRequest
    | WithdrawProposalOp WithdrawProposalRequest
    | ConfirmAssessmentOp ConfirmAssessmentRequest
    | WithdrawAssessmentOp WithdrawAssessmentRequest
    | DefineImportProfileOp DefineImportProfileRequest
    | EditDraftFactOp EditDraftFactRequest
    | ReviseFactOp ReviseFactRequest
    | RecordDecisionOp RecordDecisionRequest
    | ProposeDecisionOp ProposeDecisionRequest
    | SupersedeDecisionOp SupersedeDecisionRequest
    | ProposeAssessmentOp ProposeAssessmentRequest
    | SupersedeAssessmentOp SupersedeAssessmentRequest
    | AdoptPolicyVersionOp AdoptPolicyVersionRequest
    | AmendReportOp AmendReportRequest
    | ConfirmDocumentFieldsOp ConfirmDocumentFieldsRequest
    | ChangeBookSettingOp ChangeBookSettingRequest
    | AddAccountOp AddAccountRequest
    | AddSubaccountOp AddSubaccountRequest
    | ChangeSubaccountOp ChangeSubaccountRequest
    | DeactivateAccountOp DeactivateAccountRequest
    | DeactivateSubaccountOp DeactivateSubaccountRequest
    | MoveAccountOp MoveAccountRequest
    | ReactivateAccountOp ReactivateAccountRequest
    | ReactivateSubaccountOp ReactivateSubaccountRequest
    | RenameAccountOp RenameAccountRequest
    | SetSubaccountRequirementOp SetSubaccountRequirementRequest
    | ApplyJournalTemplateOp ApplyJournalTemplateRequest
    | ChangeCounterpartyOp ChangeCounterpartyRequest
    | ChangeJournalTemplateOp ChangeJournalTemplateRequest
    | ChangeOfficeOp ChangeOfficeRequest
    | CloseOfficeOp CloseOfficeRequest
    | DeactivateCounterpartyOp DeactivateCounterpartyRequest
    | DeactivateJournalTemplateOp DeactivateJournalTemplateRequest
    | ReactivateCounterpartyOp ReactivateCounterpartyRequest
    | ReactivateJournalTemplateOp ReactivateJournalTemplateRequest
    | RegisterCounterpartyOp RegisterCounterpartyRequest
    | RegisterJournalTemplateOp RegisterJournalTemplateRequest
    | RegisterRecurringOp RegisterRecurringRequest
    | ChangeRecurringAmountOp ChangeRecurringAmountRequest
    | StopRecurringOp StopRecurringRequest
    | DraftOccurrenceOp DraftOccurrenceRequest
    | DraftDueOccurrencesOp DraftDueOccurrencesRequest
    | DraftReversalOp DraftReversalRequest
    | DraftDueReversalsOp
    | WithdrawReversalOp WithdrawReversalRequest
    | RegisterOfficeOp RegisterOfficeRequest
    | SetPrimaryOfficeOp SetPrimaryOfficeRequest
    | PostValidDraftsOp PostValidDraftsRequest
    | ReassessComplianceOp ReassessComplianceRequest
    | ClassifyEvidenceOp ClassifyEvidenceRequest
    | EstablishObligationOp EstablishObligationRequest
    | RecalculateRetentionOp RecalculateRetentionRequest
    | ReleaseObligationOp ReleaseObligationRequest
    | RecordPreservationOp RecordPreservationRequest
    | DeclarePracticeOp DeclarePracticeRequest
    | RelinkObservationOp RelinkObservationRequest
    | -- | 明細のファイルの取込（ファイル・取込プロファイル・口座の科目コード・網羅する期間）
      ImportStatementOp FilePath Text Text (Maybe (Day, Day))
    | -- | 取引の記録（画面の取引の入力欄と同じ値。欄の読み方と検証は画面と共有する）
      RecordTransactionOp [(TransactionField, Text)]
    deriving stock (Eq, Show)
