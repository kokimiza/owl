{-# LANGUAGE TemplateHaskell #-}

{- | 文言：記録の操作のコマンド（設計書 11.2）の結果。
文言の正本は @messages/cli/operation/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Operation
    ( Done (..)
    , doneText
    , draftsRemainingText
    , noBookText
    , importCountsText
    , statementUnreadableText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/operation"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 記録した操作。
data Done
    = Closed
    | YearClosed
    | Reopened
    | YearAdded
    | ResourceRegistered
    | Available
    | Valued
    | Revised
    | Depreciated
    | Disposed
    | Finalized
    | Approved
    | Issued
    | Cleared
    | ClearingCancelled
    | ClearingCorrected
    | ReconciliationStarted
    | Paired
    | Unpaired
    | Justified
    | ReconciliationConfirmed
    | TaxpayerRegistered
    | ProfileRecorded
    | ProfileCorrected
    | MethodSelected
    | TaxAssessed
    | TaxReassessed
    | FactConfirmed
    | FactDiscarded
    | FactRetracted
    | FactsLinked
    | FactLinkRevoked
    | ObservationIdentified
    | CandidateRejected
    | DuplicateMarked
    | ObservationIgnored
    | ObservationUnresolved
    | EvidenceLinked
    | EvidenceUnlinked
    | EvidenceSuperseded
    | EvidenceWithdrawn
    | EvidenceWaived
    | WaiverRevoked
    | EvidenceCounterpartyChanged
    | DraftCreated
    | HeaderEdited
    | LineAdded
    | LineEdited
    | LineRemoved
    | DraftDiscarded
    | Distinguished
    | Posted
    | Reversed
    | DecisionConfirmed
    | ProposalWithdrawn
    | AssessmentConfirmed
    | AssessmentWithdrawn
    | ProfileDefined
    | StatementImported
    | FactEdited
    | FactRevised
    | DecisionRecorded
    | DecisionProposed
    | DecisionSuperseded
    | AssessmentProposed
    | AssessmentSuperseded
    | PolicyAdopted
    | ReportAmended
    | FieldsConfirmed
    | BookSettingChanged
    | AccountAdded
    | AccountRenamed
    | AccountMoved
    | AccountDeactivated
    | AccountReactivated
    | SubaccountAdded
    | SubaccountChanged
    | SubaccountDeactivated
    | SubaccountReactivated
    | SubaccountRequirementSet
    | OfficeRegistered
    | OfficeChanged
    | OfficePrimarySet
    | OfficeClosed
    | CounterpartyRegistered
    | CounterpartyChanged
    | CounterpartyDeactivated
    | CounterpartyReactivated
    | TemplateRegistered
    | TemplateChanged
    | TemplateDeactivated
    | TemplateReactivated
    | TemplateApplied
    | DimensionAdded
    | DimensionValueRecorded
    | DimensionValueRevised
    | DimensionStopped
    | AxisRequirementRecorded
    | LineRetagged
    | LineTaxConfirmed
    | ReturnRecorded
    | ReturnRecordWithdrawn
    | DepartmentAdded
    | DepartmentShut
    | HierarchyAdopted
    | RecurringAdded
    | RecurringRepriced
    | RecurringEnded
    | OccurrenceDrafted
    | PlanWithdrawn
    | DraftsPosted
    | ComplianceReassessed
    | EvidenceClassified
    | ObligationEstablished
    | RetentionRecalculated
    | ObligationReleased
    | PreservationMeasured
    | PracticeDeclared
    | ObservationRelinked
    deriving stock (Bounded, Enum, Eq, Show)


-- | 記録した操作と、応答に含まれる識別子（短縮 ID）。
doneText :: Language -> Done -> [Text] -> Text
doneText lang done shown = message (localeOf lang) ids
    where
        ids = if null shown then none (localeOf lang) else T.unwords shown
        message = case done of
            Closed -> closed
            YearClosed -> yearClosed
            Reopened -> reopened
            YearAdded -> yearAdded
            ResourceRegistered -> resourceRegistered
            Available -> available
            Valued -> valued
            Revised -> revised
            Depreciated -> depreciated
            Disposed -> disposed
            Finalized -> finalized
            Approved -> approved
            Issued -> issued
            Cleared -> cleared
            ClearingCancelled -> clearingCancelled
            ClearingCorrected -> clearingCorrected
            ReconciliationStarted -> reconciliationStarted
            Paired -> paired
            Unpaired -> unpaired
            Justified -> justified
            ReconciliationConfirmed -> reconciliationConfirmed
            TaxpayerRegistered -> taxpayerRegistered
            ProfileRecorded -> profileRecorded
            ProfileCorrected -> profileCorrected
            MethodSelected -> methodSelected
            TaxAssessed -> taxAssessed
            TaxReassessed -> taxReassessed
            FactConfirmed -> factConfirmed
            FactDiscarded -> factDiscarded
            FactRetracted -> factRetracted
            FactsLinked -> factsLinked
            FactLinkRevoked -> factLinkRevoked
            ObservationIdentified -> observationIdentified
            CandidateRejected -> candidateRejected
            DuplicateMarked -> duplicateMarked
            ObservationIgnored -> observationIgnored
            ObservationUnresolved -> observationUnresolved
            EvidenceLinked -> evidenceLinked
            EvidenceUnlinked -> evidenceUnlinked
            EvidenceSuperseded -> evidenceSuperseded
            EvidenceWithdrawn -> evidenceWithdrawn
            EvidenceWaived -> evidenceWaived
            WaiverRevoked -> waiverRevoked
            EvidenceCounterpartyChanged -> evidenceCounterpartyChanged
            DraftCreated -> draftCreated
            HeaderEdited -> headerEdited
            LineAdded -> lineAdded
            LineEdited -> lineEdited
            LineRemoved -> lineRemoved
            DraftDiscarded -> draftDiscarded
            Distinguished -> entriesDistinguished
            Posted -> posted
            Reversed -> reversed
            DecisionConfirmed -> decisionConfirmed
            ProposalWithdrawn -> proposalWithdrawn
            AssessmentConfirmed -> assessmentConfirmed
            AssessmentWithdrawn -> assessmentWithdrawn
            ProfileDefined -> profileDefined
            StatementImported -> statementImported
            FactEdited -> factEdited
            FactRevised -> factRevised
            DecisionRecorded -> decisionRecorded
            DecisionProposed -> decisionProposed
            DecisionSuperseded -> decisionSuperseded
            AssessmentProposed -> assessmentProposed
            AssessmentSuperseded -> assessmentSuperseded
            PolicyAdopted -> policyAdopted
            ReportAmended -> reportAmended
            FieldsConfirmed -> fieldsConfirmed
            BookSettingChanged -> bookSettingChanged
            AccountAdded -> accountAdded
            AccountRenamed -> accountRenamed
            AccountMoved -> accountMoved
            AccountDeactivated -> accountDeactivated
            AccountReactivated -> accountReactivated
            SubaccountAdded -> subaccountAdded
            SubaccountChanged -> subaccountChanged
            SubaccountDeactivated -> subaccountDeactivated
            SubaccountReactivated -> subaccountReactivated
            SubaccountRequirementSet -> subaccountRequirementSet
            OfficeRegistered -> officeRegistered
            OfficeChanged -> officeChanged
            OfficePrimarySet -> officePrimarySet
            OfficeClosed -> officeClosed
            CounterpartyRegistered -> counterpartyRegistered
            CounterpartyChanged -> counterpartyChanged
            CounterpartyDeactivated -> counterpartyDeactivated
            CounterpartyReactivated -> counterpartyReactivated
            TemplateRegistered -> templateRegistered
            TemplateChanged -> templateChanged
            TemplateDeactivated -> templateDeactivated
            TemplateReactivated -> templateReactivated
            TemplateApplied -> templateApplied
            DimensionAdded -> dimensionAdded
            DimensionValueRecorded -> dimensionValueRecorded
            DimensionValueRevised -> dimensionValueRevised
            DimensionStopped -> dimensionStopped
            AxisRequirementRecorded -> axisRequirementRecorded
            LineRetagged -> lineRetagged
            LineTaxConfirmed -> lineTaxConfirmed
            ReturnRecorded -> returnRecorded
            ReturnRecordWithdrawn -> returnRecordWithdrawn
            DepartmentAdded -> departmentAdded
            DepartmentShut -> departmentShut
            HierarchyAdopted -> hierarchyAdopted
            RecurringAdded -> recurringAdded
            RecurringRepriced -> recurringRepriced
            RecurringEnded -> recurringEnded
            OccurrenceDrafted -> occurrenceDrafted
            PlanWithdrawn -> planWithdrawn
            DraftsPosted -> draftsPosted
            ComplianceReassessed -> complianceReassessed
            EvidenceClassified -> evidenceClassified
            ObligationEstablished -> obligationEstablished
            RetentionRecalculated -> retentionRecalculated
            ObligationReleased -> obligationReleased
            PreservationMeasured -> preservationMeasured
            PracticeDeclared -> practiceDeclared
            ObservationRelinked -> observationRelinked


-- | 確定できずに残した下書き（短縮 ID）。
draftsRemainingText :: Language -> [Text] -> Text
draftsRemainingText lang = draftsRemaining (localeOf lang) . T.unwords


-- | 取込の件数：行・新規・重複・要確認・失敗。
importCountsText :: Language -> Int -> Int -> Int -> Int -> Int -> Text
importCountsText lang rows new duplicates review failed =
    -- 生成した関数のパラメータは名前の順（duplicates・failed・new・review・rows）
    importCounts (localeOf lang) duplicates failed new review rows


statementUnreadableText :: Language -> Text -> Text
statementUnreadableText lang = statementUnreadable (localeOf lang)


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)
