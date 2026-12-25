{- | 書き出し（@owl export all@）の集約の中に現れる記録の型と欄の分類（設計書 10.4、FR-EXP-001）。

型は 'Data' の型名、欄は記録の欄名（欄名のない構成子は構成子名）。表にない型と欄は書き出さず、未分類として欠落に示す
（新しい型や欄は、出すか伏せるかを決めるまで出ない）。集約から辿れる型と欄がすべて載っていることは、型を辿るテストで確かめる。
-}
module Query.ExportClassification
    ( FieldExport (..)
    , recordClassification
    )
where

import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map


{- | 欄を出すか、伏せるか。伏せた欄は欠落として示す（'Query.Export.OmissionAuthenticationMaterial'）。
認証の材料（パスキーの署名・公開鍵、招待の秘密のハッシュ）は会計の説明に要らず、出すと悪用の足掛かりになる。
-}
data FieldExport = ExportField | WithheldAuthentication
    deriving stock (Eq, Show)


recordClassification :: Map String (Map String FieldExport)
recordClassification =
    Map.fromList
        [
            ( "Domain.Actor.Approval.ActorClaim"
            , fields
                [ ("Approved", ExportField)
                , ("Declared", ExportField)
                , ("Registered", ExportField)
                , ("SignedIn", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.Actor"
            , fields
                [ ("actorId", ExportField)
                , ("actorName", ExportField)
                , ("actorRegisteredAt", ExportField)
                , ("actorRetirement", ExportField)
                , ("credentials", ExportField)
                , ("roles", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.ActorCredential"
            , fields
                [ ("credentialAddedAt", ExportField)
                , ("credentialId", ExportField)
                , ("credentialKey", WithheldAuthentication)
                , ("credentialLabel", ExportField)
                , ("credentialRevocation", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.ActorInvitation"
            , fields
                [ ("invitationExpiresAt", ExportField)
                , ("invitationSecretHash", WithheldAuthentication)
                , ("invitationTarget", ExportField)
                , ("isInvitationConsumed", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.State.ActorRegistry"
            , fields
                [ ("actors", ExportField)
                , ("credentialOwners", ExportField)
                , ("invitations", ExportField)
                , ("organization", ExportField)
                , ("policies", ExportField)
                , ("sessions", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.ActorRole"
            , fields
                [ ("Member", ExportField)
                , ("Owner", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.ActorSession"
            , fields
                [ ("isSessionEnded", ExportField)
                , ("sessionStart", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.ApprovalPolicy"
            , fields
                [ ("ApprovalOptional", ExportField)
                , ("ApprovalRequired", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Key.CredentialId"
            , fields
                [ ("CredentialId", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.InvitationTarget"
            , fields
                [ ("ExistingActor", ExportField)
                , ("NewActor", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Key.PasskeyEvidence"
            , fields
                [ ("evidenceAuthenticatorData", WithheldAuthentication)
                , ("evidenceClientData", WithheldAuthentication)
                , ("evidenceCredential", WithheldAuthentication)
                , ("evidenceSignature", WithheldAuthentication)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Key.PasskeyPublicKey"
            , fields
                [ ("PasskeyPublicKey", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.Revocation"
            , fields
                [ ("ResetByRecovery", ExportField)
                , ("RevokedFor", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.SessionStart"
            , fields
                [ ("sessionEvidence", WithheldAuthentication)
                , ("sessionTerms", ExportField)
                ]
            )
        ,
            ( "Domain.Actor.Registry.Entity.SessionTerms"
            , fields
                [ ("termsActor", ExportField)
                , ("termsBook", ExportField)
                , ("termsEpoch", ExportField)
                , ("termsExpiresAt", ExportField)
                , ("termsPeer", ExportField)
                , ("termsSession", ExportField)
                , ("termsStartedAt", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentActor"
            , fields
                [ ("agentActorId", ExportField)
                , ("agentActorInput", ExportField)
                , ("agentActorStateKind", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentDraft"
            , fields
                [ ("draftAgent", ExportField)
                , ("draftIdOf", ExportField)
                , ("draftOn", ExportField)
                , ("draftPermission", ExportField)
                , ("draftStatus", ExportField)
                , ("draftSummary", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentInput"
            , fields
                [ ("agentName", ExportField)
                , ("agentResponsible", ExportField)
                , ("agentScope", ExportField)
                , ("agentValidTo", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentPermission"
            , fields
                [ ("DraftFact", ExportField)
                , ("DraftJournal", ExportField)
                , ("ProposeDecision", ExportField)
                , ("ReadOnly", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentState"
            , fields
                [ ("agents", ExportField)
                , ("drafts", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.AgentStateKind"
            , fields
                [ ("AgentActive", ExportField)
                , ("AgentRevoked", ExportField)
                , ("AgentSuspended", ExportField)
                ]
            )
        ,
            ( "Domain.AgentActor.DraftStatus"
            , fields
                [ ("DraftApproved", ExportField)
                , ("DraftPending", ExportField)
                , ("DraftRejected", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.AffectedPeriod"
            , fields
                [ ("affectedPeriod", ExportField)
                , ("closedBy", ExportField)
                , ("reportedIn", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.Answer"
            , fields
                [ ("No", ExportField)
                , ("Undetermined", ExportField)
                , ("Yes", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.Assessment"
            , fields
                [ ("Assessment", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.AssessmentContent"
            , fields
                [ ("ErrorContent", ExportField)
                , ("MaterialityContent", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.AssessmentState"
            , fields
                [ ("AssessmentState", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.AssessmentStatus"
            , fields
                [ ("Confirmed", ExportField)
                , ("Proposed", ExportField)
                , ("Superseded", ExportField)
                , ("Withdrawn", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.ErrorConclusion"
            , fields
                [ ("CurrentPeriodError", ExportField)
                , ("NotAnError", ExportField)
                , ("PriorPeriodError", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.FactorKind"
            , fields
                [ ("AffectsUsersDecisions", ExportField)
                , ("ChangesTrend", ExportField)
                , ("EarningsManagement", ExportField)
                , ("Fraud", ExportField)
                , ("LegalViolation", ExportField)
                , ("OtherFactor", ExportField)
                , ("RelatedParty", ExportField)
                , ("TurnsProfitIntoLoss", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.Materiality"
            , fields
                [ ("Material", ExportField)
                , ("NotMaterial", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.Measure"
            , fields
                [ ("Measure", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.QualitativeFactor"
            , fields
                [ ("QualitativeFactor", ExportField)
                ]
            )
        ,
            ( "Domain.Assessment.ReportStage"
            , fields
                [ ("Approved", ExportField)
                , ("Finalized", ExportField)
                , ("Issued", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.AssetAccounts"
            , fields
                [ ("AssetAccounts", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.State.AssetState"
            , fields
                [ ("AssetState", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.AssetValuation"
            , fields
                [ ("acquisitionCost", ExportField)
                , ("assetAccounts", ExportField)
                , ("capitalization", ExportField)
                , ("disposal", ExportField)
                , ("estimates", ExportField)
                , ("valuedResource", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.Disposal"
            , fields
                [ ("Disposal", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.EconomicResource"
            , fields
                [ ("EconomicResource", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.EstimateInput"
            , fields
                [ ("EstimateInput", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.EstimateVersion"
            , fields
                [ ("carryingBase", ExportField)
                , ("effectiveFrom", ExportField)
                , ("estimateKey", ExportField)
                , ("estimateTerms", ExportField)
                , ("policyRef", ExportField)
                , ("roundingMethod", ExportField)
                ]
            )
        ,
            ( "Domain.Asset.Resource.ResourceInput"
            , fields
                [ ("acquiredOn", ExportField)
                , ("acquisitionFacts", ExportField)
                , ("availableOn", ExportField)
                , ("resourceName", ExportField)
                , ("serialNumber", ExportField)
                ]
            )
        ,
            ( "Domain.Book.Account.Side"
            , fields
                [ ("Credit", ExportField)
                , ("Debit", ExportField)
                ]
            )
        ,
            ( "Domain.Book.Transaction.TxHeader"
            , fields
                [ ("txActor", ExportField)
                , ("txBook", ExportField)
                , ("txId", ExportField)
                , ("txLink", ExportField)
                , ("txRecordedAt", ExportField)
                ]
            )
        ,
            ( "Domain.Book.Transaction.TxLink"
            , fields
                [ ("Follows", ExportField)
                , ("Genesis", ExportField)
                , ("Merges", ExportField)
                , ("Resolves", ExportField)
                ]
            )
        ,
            ( "Domain.Clearing.Clearing.Allocation"
            , fields
                [ ("Allocation", ExportField)
                ]
            )
        ,
            ( "Domain.Clearing.Clearing.Clearing"
            , fields
                [ ("allocations", ExportField)
                , ("appliedOn", ExportField)
                , ("clearingAccount", ExportField)
                , ("clearingId", ExportField)
                , ("clearingStatus", ExportField)
                , ("memo", ExportField)
                , ("replaces", ExportField)
                ]
            )
        ,
            ( "Domain.Clearing.Clearing.ClearingState"
            , fields
                [ ("ClearingState", ExportField)
                ]
            )
        ,
            ( "Domain.Clearing.Clearing.ClearingStatus"
            , fields
                [ ("Active", ExportField)
                , ("Cancelled", ExportField)
                ]
            )
        ,
            ( "Domain.Closing.Ack"
            , fields
                [ ("Ack", ExportField)
                ]
            )
        ,
            ( "Domain.Closing.CloseStatus"
            , fields
                [ ("Active", ExportField)
                , ("Reopened", ExportField)
                ]
            )
        ,
            ( "Domain.Closing.CloseTarget"
            , fields
                [ ("AnnualPeriod", ExportField)
                , ("MonthlyPeriod", ExportField)
                ]
            )
        ,
            ( "Domain.Closing.ClosingState"
            , fields
                [ ("ClosingState", ExportField)
                ]
            )
        ,
            ( "Domain.Closing.PeriodClose"
            , fields
                [ ("closeKey", ExportField)
                , ("completedChecks", ExportField)
                , ("coveredDates", ExportField)
                , ("finalizedReports", ExportField)
                , ("governingPolicies", ExportField)
                , ("recordedAcks", ExportField)
                , ("recordedStatus", ExportField)
                , ("sequenceNumber", ExportField)
                , ("targetScope", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Agreement.AgreedTerms"
            , fields
                [ ("agreedAmendments", ExportField)
                , ("agreedTerms", ExportField)
                , ("counterpartySchedules", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.Apportionment"
            , fields
                [ ("apportionmentNumber", ExportField)
                , ("apportionmentStatus", ExportField)
                , ("apportionmentTerms", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.ApportionmentBasis"
            , fields
                [ ("ByCalendarMonth", ExportField)
                , ("ByContractMonth", ExportField)
                , ("ByDay", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.ApportionmentSide"
            , fields
                [ ("PaidInAdvance", ExportField)
                , ("ReceivedInAdvance", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.ApportionmentStatus"
            , fields
                [ ("Apportioning", ExportField)
                , ("ApportionmentRetracted", ExportField)
                , ("EndedEarly", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.ApportionmentTerms"
            , fields
                [ ("apportionedTotal", ExportField)
                , ("apportionmentBasis", ExportField)
                , ("apportionmentRounding", ExportField)
                , ("apportionmentSide", ExportField)
                , ("servicePeriod", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Apportionment.FirstMonth"
            , fields
                [ ("CountFirstMonth", ExportField)
                , ("SkipFirstMonth", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Purpose.SettlementPurpose"
            , fields
                [ ("Fees", ExportField)
                , ("Interest", ExportField)
                , ("Principal", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Line.LineKey"
            , fields
                [ ("Installment", ExportField)
                , ("OpeningInterest", ExportField)
                , ("PrepaymentLine", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Settlement.AllocationBasis"
            , fields
                [ ("AgreedByParties", ExportField)
                , ("AgreedInContract", ExportField)
                , ("StatutoryOrder", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Settlement.Settlement"
            , fields
                [ ("settledBy", ExportField)
                , ("settledLine", ExportField)
                , ("settlementBasis", ExportField)
                , ("settlementParts", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Settlement.SettlementPart"
            , fields
                [ ("partAmount", ExportField)
                , ("partLine", ExportField)
                , ("partPurpose", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.Amendment"
            , fields
                [ ("PrincipalPrepaid", ExportField)
                , ("TermsAmended", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.BoundaryDays"
            , fields
                [ ("ExcludeBothDays", ExportField)
                , ("ExcludeFirstDay", ExportField)
                , ("ExcludeLastDay", ExportField)
                , ("IncludeBothDays", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.DailyBasis"
            , fields
                [ ("Over365", ExportField)
                , ("OverActualYear", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.DayCount"
            , fields
                [ ("Daily", ExportField)
                , ("Monthly", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.DueDateRule"
            , fields
                [ ("cycleInMonths", ExportField)
                , ("dueDay", ExportField)
                , ("firstDueOn", ExportField)
                , ("holidayRule", ExportField)
                , ("numberOfDues", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.DueDay"
            , fields
                [ ("EndOfMonth", ExportField)
                , ("SameDayOfMonth", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.FinancingSide"
            , fields
                [ ("Borrowed", ExportField)
                , ("Lent", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.FinancingTerms"
            , fields
                [ ("dueDates", ExportField)
                , ("interest", ExportField)
                , ("opening", ExportField)
                , ("rates", ExportField)
                , ("repayment", ExportField)
                , ("side", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.HolidayRule"
            , fields
                [ ("KeepDueDate", ExportField)
                , ("NextBusinessDay", ExportField)
                , ("NextBusinessDayInMonth", ExportField)
                , ("PreviousBusinessDay", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.InterestConvention"
            , fields
                [ ("dayCount", ExportField)
                , ("rounding", ExportField)
                , ("timing", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.InterestTiming"
            , fields
                [ ("InAdvance", ExportField)
                , ("InArrears", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.MovedDates"
            , fields
                [ ("CountToMovedDate", ExportField)
                , ("CountToOriginalDate", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.OpeningPrincipal"
            , fields
                [ ("AtInception", ExportField)
                , ("CarriedIn", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.Prepayment"
            , fields
                [ ("prepaidAmount", ExportField)
                , ("prepaymentEffect", ExportField)
                , ("prepaymentInterest", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.PrepaymentEffect"
            , fields
                [ ("KeepPayment", ExportField)
                , ("ReducePayment", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.PrepaymentInterest"
            , fields
                [ ("PayOnNextDue", ExportField)
                , ("PayWithPrepayment", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Agreement.RecordedAmendment"
            , fields
                [ ("amendmentReason", ExportField)
                , ("recordedAmendment", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.RepaymentMethod"
            , fields
                [ ("Bullet", ExportField)
                , ("LevelPayment", ExportField)
                , ("LevelPrincipal", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Schedule.Terms.TermsChange"
            , fields
                [ ("ChangeDueDates", ExportField)
                , ("ChangeInterest", ExportField)
                , ("ChangeRate", ExportField)
                , ("ChangeRepayment", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Content.BillingCycle"
            , fields
                [ ("BillingCycle", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Record.Contract"
            , fields
                [ ("contractApportionments", ExportField)
                , ("contractContent", ExportField)
                , ("contractEvidence", ExportField)
                , ("contractId", ExportField)
                , ("contractSettlements", ExportField)
                , ("contractTerms", ExportField)
                , ("terminatedOn", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Content.ContractInput"
            , fields
                [ ("contractCounterparty", ExportField)
                , ("contractEndsOn", ExportField)
                , ("contractKind", ExportField)
                , ("contractNote", ExportField)
                , ("contractNoticeDays", ExportField)
                , ("contractPayment", ExportField)
                , ("contractRenewal", ExportField)
                , ("contractStartsOn", ExportField)
                , ("contractTitle", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Content.ContractKind"
            , fields
                [ ("InsuranceContract", ExportField)
                , ("LeaseContract", ExportField)
                , ("LoanContract", ExportField)
                , ("OtherContract", ExportField)
                , ("ServiceContract", ExportField)
                , ("SubscriptionContract", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.State.ContractState"
            , fields
                [ ("ContractState", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.CounterpartySchedule.CounterpartySchedule"
            , fields
                [ ("scheduleEvidence", ExportField)
                , ("scheduleMadeOn", ExportField)
                , ("statedPayments", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.CounterpartySchedule.RecordedSchedule"
            , fields
                [ ("amendmentsBefore", ExportField)
                , ("recordedNumber", ExportField)
                , ("recordedSchedule", ExportField)
                , ("withdrawnFor", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.CounterpartySchedule.StatedPayment"
            , fields
                [ ("statedDueOn", ExportField)
                , ("statedInterest", ExportField)
                , ("statedNumber", ExportField)
                , ("statedPrincipal", ExportField)
                , ("statedRemaining", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Content.PaymentTerms"
            , fields
                [ ("firstPaymentOn", ExportField)
                , ("paymentAmount", ExportField)
                , ("paymentCycle", ExportField)
                ]
            )
        ,
            ( "Domain.Contract.Content.RenewalTerms"
            , fields
                [ ("AutoRenewal", ExportField)
                , ("ManualRenewal", ExportField)
                , ("NoRenewal", ExportField)
                ]
            )
        ,
            ( "Domain.Deadline.Completion.DeadlineCompletion"
            , fields
                [ ("completionKey", ExportField)
                , ("completionNote", ExportField)
                , ("completionOn", ExportField)
                ]
            )
        ,
            ( "Domain.Deadline.Completion.DeadlineCompletionState"
            , fields
                [ ("DeadlineCompletionState", ExportField)
                ]
            )
        ,
            ( "Domain.Deadline.Derivation.DeadlineKey"
            , fields
                [ ("ContractDeadlineKey", ExportField)
                , ("TaxDeadlineKey", ExportField)
                ]
            )
        ,
            ( "Domain.Deadline.Types.DeadlineCategory"
            , fields
                [ ("ContractNotice", ExportField)
                , ("ContractPayment", ExportField)
                , ("Notification", ExportField)
                , ("OtherDeadline", ExportField)
                , ("TaxFiling", ExportField)
                , ("TaxPayment", ExportField)
                ]
            )
        ,
            ( "Domain.Deadline.Types.DueOffset"
            , fields
                [ ("DaysAfterPeriodEnd", ExportField)
                , ("FixedDayAfterPeriodEnd", ExportField)
                , ("MonthsAfterPeriodEnd", ExportField)
                , ("MonthsAfterPeriodStart", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.AccountingDecision"
            , fields
                [ ("appliedPolicy", ExportField)
                , ("decisionKey", ExportField)
                , ("factRevisions", ExportField)
                , ("recordedInput", ExportField)
                , ("recordedStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.Amends"
            , fields
                [ ("AmendsByAdjustment", ExportField)
                , ("AmendsByCorrection", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.Calculation"
            , fields
                [ ("calculationInputs", ExportField)
                , ("calculationMethod", ExportField)
                , ("calculationResult", ExportField)
                , ("calculationRounding", ExportField)
                , ("calculationSteps", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.DecisionInput"
            , fields
                [ ("inputActor", ExportField)
                , ("inputBasisFacts", ExportField)
                , ("inputCalculation", ExportField)
                , ("inputChange", ExportField)
                , ("inputDecidedOn", ExportField)
                , ("inputEffectiveOn", ExportField)
                , ("inputEstimates", ExportField)
                , ("inputImpracticable", ExportField)
                , ("inputKind", ExportField)
                , ("inputManual", ExportField)
                , ("inputOutcome", ExportField)
                , ("inputPeriodEffects", ExportField)
                , ("inputReason", ExportField)
                , ("inputSubjects", ExportField)
                , ("inputTreatment", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.DecisionKind"
            , fields
                [ ("Classification", ExportField)
                , ("Estimate", ExportField)
                , ("Measurement", ExportField)
                , ("NonRecognition", ExportField)
                , ("Recognition", ExportField)
                , ("Settlement", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.State.DecisionState"
            , fields
                [ ("DecisionState", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.DecisionStatus"
            , fields
                [ ("Confirmed", ExportField)
                , ("Proposed", ExportField)
                , ("Superseded", ExportField)
                , ("Withdrawn", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.EstimateBasis"
            , fields
                [ ("estimateAssumptions", ExportField)
                , ("estimateEffectiveOn", ExportField)
                , ("estimateName", ExportField)
                , ("estimateUnit", ExportField)
                , ("estimateValue", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.Outcome"
            , fields
                [ ("NoPosting", ExportField)
                , ("Postings", ExportField)
                ]
            )
        ,
            ( "Domain.Decision.Record.PeriodEffect"
            , fields
                [ ("effectAccount", ExportField)
                , ("effectAmount", ExportField)
                , ("effectCalculation", ExportField)
                , ("effectYear", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.Closure"
            , fields
                [ ("closureIdOf", ExportField)
                , ("closureInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.ClosureInput"
            , fields
                [ ("closureEffectiveOn", ExportField)
                , ("closureKind", ExportField)
                , ("closureReason", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.ClosureKind"
            , fields
                [ ("BusinessClosure", ExportField)
                , ("Dissolution", ExportField)
                , ("LiquidationCompleted", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.FiscalYearChange"
            , fields
                [ ("fiscalYearChangeIdOf", ExportField)
                , ("fiscalYearChangeInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.FiscalYearChangeInput"
            , fields
                [ ("changeDecidedOn", ExportField)
                , ("changeFiscalYear", ExportField)
                , ("changeReason", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.GoingConcernAssessment"
            , fields
                [ ("goingConcernAssessmentIdOf", ExportField)
                , ("goingConcernAssessmentInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.GoingConcernAssessmentInput"
            , fields
                [ ("assessmentBasis", ExportField)
                , ("assessmentConclusion", ExportField)
                , ("assessmentEvaluator", ExportField)
                , ("assessmentManagementPlan", ExportField)
                , ("assessmentOn", ExportField)
                , ("assessmentPeriodLabel", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.GoingConcernConclusion"
            , fields
                [ ("GoingConcernBasisNotAppropriate", ExportField)
                , ("MaterialUncertainty", ExportField)
                , ("NoMaterialUncertainty", ExportField)
                ]
            )
        ,
            ( "Domain.EntityLifecycle.LifecycleState"
            , fields
                [ ("closuresOf", ExportField)
                , ("fiscalYearChangesOf", ExportField)
                , ("goingConcernAssessmentsOf", ExportField)
                ]
            )
        ,
            ( "Domain.Evidence.Document.AcquisitionMethod"
            , fields
                [ ("EInvoice", ExportField)
                , ("ElectronicTransaction", ExportField)
                , ("EmailAttachment", ExportField)
                , ("EmailBody", ExportField)
                , ("ExternalSystemImport", ExportField)
                , ("ManualImport", ExportField)
                , ("OtherAcquisition", ExportField)
                , ("PaperOriginal", ExportField)
                , ("ScannedPaper", ExportField)
                , ("WebDownload", ExportField)
                ]
            )
        ,
            ( "Domain.Evidence.Document.DocumentKind"
            , fields
                [ ("BankStatement", ExportField)
                , ("CardStatement", ExportField)
                , ("Contract", ExportField)
                , ("CreditNote", ExportField)
                , ("DebitNote", ExportField)
                , ("DeliveryNote", ExportField)
                , ("Invoice", ExportField)
                , ("OtherBusinessDocument", ExportField)
                , ("PaymentNotice", ExportField)
                , ("PurchaseOrder", ExportField)
                , ("Receipt", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.BusinessEvent"
            , fields
                [ ("factKey", ExportField)
                , ("recordedOrigin", ExportField)
                , ("recordedStatus", ExportField)
                , ("revisions", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactContent"
            , fields
                [ ("amount", ExportField)
                , ("contract", ExportField)
                , ("counterparty", ExportField)
                , ("dates", ExportField)
                , ("description", ExportField)
                , ("items", ExportField)
                , ("kind", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactDates"
            , fields
                [ ("availableOn", ExportField)
                , ("contractedOn", ExportField)
                , ("invoicedOn", ExportField)
                , ("occurredOn", ExportField)
                , ("settledOn", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactKind"
            , fields
                [ ("Borrowing", ExportField)
                , ("CapitalContribution", ExportField)
                , ("OtherFact", ExportField)
                , ("OwnerContribution", ExportField)
                , ("OwnerDrawing", ExportField)
                , ("Payment", ExportField)
                , ("Purchase", ExportField)
                , ("Receipt", ExportField)
                , ("Refund", ExportField)
                , ("Repayment", ExportField)
                , ("ResourceAcquisition", ExportField)
                , ("ResourceDisposal", ExportField)
                , ("Return", ExportField)
                , ("Sale", ExportField)
                , ("Transfer", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactLink"
            , fields
                [ ("FactLink", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactLinkStatus"
            , fields
                [ ("FactLinkActive", ExportField)
                , ("FactLinkRevokedStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactOrigin"
            , fields
                [ ("Manual", ExportField)
                , ("Observed", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactRelationKind"
            , fields
                [ ("Modifies", ExportField)
                , ("Refunds", ExportField)
                , ("RelatedTo", ExportField)
                , ("Returns", ExportField)
                , ("Settles", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactState"
            , fields
                [ ("discardedFacts", ExportField)
                , ("factLinks", ExportField)
                , ("facts", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.FactStatus"
            , fields
                [ ("Confirmed", ExportField)
                , ("Draft", ExportField)
                , ("Retracted", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.KnownOn"
            , fields
                [ ("Declared", ExportField)
                , ("DefaultedToRecordedDay", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.Revision"
            , fields
                [ ("Revision", ExportField)
                ]
            )
        ,
            ( "Domain.Fact.RevisionKind"
            , fields
                [ ("AddsInformation", ExportField)
                , ("CorrectsRecord", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.AmountColumns"
            , fields
                [ ("InOut", ExportField)
                , ("Signed", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.AmountFormat"
            , fields
                [ ("AmountFormat", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.Column"
            , fields
                [ ("Named", ExportField)
                , ("Numbered", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Batch.Coverage"
            , fields
                [ ("DeclaredCoverage", ExportField)
                , ("InferredCoverage", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.DateFormat"
            , fields
                [ ("YmdHyphen", ExportField)
                , ("YmdSlash", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Observation.DuplicateBasis"
            , fields
                [ ("FingerprintMatch", ExportField)
                , ("UserConfirmedDuplicate", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.Encoding"
            , fields
                [ ("Cp932", ExportField)
                , ("Utf8", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Batch.ImportBatch"
            , fields
                [ ("ImportBatch", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Batch.ImportResult"
            , fields
                [ ("ImportResult", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.State.IngestionState"
            , fields
                [ ("IngestionState", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.NegativeFormat"
            , fields
                [ ("Minus", ExportField)
                , ("Parentheses", ExportField)
                , ("Triangle", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Row.NormalizedRow"
            , fields
                [ ("rowAmount", ExportField)
                , ("rowBalance", ExportField)
                , ("rowCounterparty", ExportField)
                , ("rowDate", ExportField)
                , ("rowDescription", ExportField)
                , ("rowReference", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Observation.Observation"
            , fields
                [ ("duplicateCandidate", ExportField)
                , ("normalizedRow", ExportField)
                , ("observedId", ExportField)
                , ("rawCells", ExportField)
                , ("rejectedFacts", ExportField)
                , ("resolution", ExportField)
                , ("rowFingerprint", ExportField)
                , ("sourceBatch", ExportField)
                , ("sourceRow", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.ProfileInput"
            , fields
                [ ("profileAmount", ExportField)
                , ("profileAmountFormat", ExportField)
                , ("profileBalance", ExportField)
                , ("profileCounterparty", ExportField)
                , ("profileDate", ExportField)
                , ("profileDelimiter", ExportField)
                , ("profileDescription", ExportField)
                , ("profileEncoding", ExportField)
                , ("profileHeaderRows", ExportField)
                , ("profileReference", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Profile.ProfileRef"
            , fields
                [ ("ProfileRef", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Observation.Resolution"
            , fields
                [ ("Duplicate", ExportField)
                , ("Identified", ExportField)
                , ("Ignored", ExportField)
                , ("Unresolved", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Row.RowError"
            , fields
                [ ("rowErrorCells", ExportField)
                , ("rowErrorIssues", ExportField)
                , ("rowErrorNumber", ExportField)
                ]
            )
        ,
            ( "Domain.Ingestion.Row.RowIssue"
            , fields
                [ ("AmbiguousColumn", ExportField)
                , ("InvalidInOut", ExportField)
                , ("MissingColumn", ExportField)
                , ("issueCell", ExportField)
                ]
            )
        ,
            ( "Domain.Label.LabelName"
            , fields
                [ ("LabelName", ExportField)
                ]
            )
        ,
            ( "Domain.Label.LabelState"
            , fields
                [ ("LabelState", ExportField)
                ]
            )
        ,
            ( "Domain.Ledger.JournalEntry.Line.LineInput"
            , fields
                [ ("liAccount", ExportField)
                , ("liAmount", ExportField)
                , ("liCounterparty", ExportField)
                , ("liDueDate", ExportField)
                , ("liMemo", ExportField)
                , ("liResource", ExportField)
                , ("liSide", ExportField)
                , ("liSubaccount", ExportField)
                , ("liTags", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Applicability"
            , fields
                [ ("forAcquisitions", ExportField)
                , ("forConsumptionTax", ExportField)
                , ("forDocuments", ExportField)
                , ("forTaxpayers", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Condition"
            , fields
                [ ("Condition", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.ConsumptionTaxStatus"
            , fields
                [ ("ExemptBusiness", ExportField)
                , ("TaxableBusiness", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.DeadlineValue"
            , fields
                [ ("deadlineValueCategory", ExportField)
                , ("deadlineValueDeferOnHoliday", ExportField)
                , ("deadlineValueOffset", ExportField)
                , ("deadlineValueUseExtension", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.EffectivePeriod"
            , fields
                [ ("appliesFrom", ExportField)
                , ("appliesUntil", ExportField)
                , ("enactedOn", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.EvaluatorVersion"
            , fields
                [ ("EvaluatorVersion", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.LegalRule"
            , fields
                [ ("appliesTo", ExportField)
                , ("effective", ExportField)
                , ("evaluator", ExportField)
                , ("exceptions", ExportField)
                , ("preconditions", ExportField)
                , ("review", ExportField)
                , ("ruleId", ExportField)
                , ("ruleName", ExportField)
                , ("ruleVersion", ExportField)
                , ("source", ExportField)
                , ("value", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.LegalRuleState"
            , fields
                [ ("adoptedRules", ExportField)
                , ("adoptedSets", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.PeriodBasis"
            , fields
                [ ("BusinessYear", ExportField)
                , ("ConsumptionTaxPeriod", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Ref.LegalRuleRef"
            , fields
                [ ("LegalRuleRef", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Ref.ReviewStatus"
            , fields
                [ ("Draft", ExportField)
                , ("PrimarySourceChecked", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Ref.RuleId"
            , fields
                [ ("RuleId", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Ref.RuleVersion"
            , fields
                [ ("RuleVersion", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.RuleException"
            , fields
                [ ("RuleException", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.RuleGap"
            , fields
                [ ("AmbiguousRules", ExportField)
                , ("DraftOnly", ExportField)
                , ("NoRuleFor", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.RuleSet"
            , fields
                [ ("storedRules", ExportField)
                , ("storedSetVersion", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.RuleSetVersion"
            , fields
                [ ("RuleSetVersion", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.RuleValue"
            , fields
                [ ("AllocationOrder", ExportField)
                , ("AmountCap", ExportField)
                , ("DeadlinePeriod", ExportField)
                , ("Flag", ExportField)
                , ("MinimumCount", ExportField)
                , ("Percentage", ExportField)
                , ("RetentionPeriod", ExportField)
                , ("Threshold", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.Source"
            , fields
                [ ("authority", ExportField)
                , ("provision", ExportField)
                , ("publishedOn", ExportField)
                , ("title", ExportField)
                , ("url", ExportField)
                , ("verifiedOn", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.StartRule"
            , fields
                [ ("DayAfterInNextYear", ExportField)
                , ("MonthsAfterPeriodEnd", ExportField)
                ]
            )
        ,
            ( "Domain.LegalRule.TaxpayerType"
            , fields
                [ ("Corporation", ExportField)
                , ("IndividualBusiness", ExportField)
                ]
            )
        ,
            ( "Domain.Management.AllocationRule.AllocationPresentation"
            , fields
                [ ("ReclassifyAllocation", ExportField)
                , ("SameLineAllocation", ExportField)
                ]
            )
        ,
            ( "Domain.Management.AllocationRule.AllocationRule"
            , fields
                [ ("allocationId", ExportField)
                , ("ruleEarliest", ExportField)
                , ("ruleLater", ExportField)
                ]
            )
        ,
            ( "Domain.Management.AllocationRule.AllocationVersion"
            , fields
                [ ("avBasis", ExportField)
                , ("avEffectiveFrom", ExportField)
                , ("avName", ExportField)
                , ("avPresentation", ExportField)
                , ("avSourceAccount", ExportField)
                , ("avSourceTags", ExportField)
                , ("avTargets", ExportField)
                ]
            )
        ,
            ( "Domain.Management.AllocationRule.BasisKind"
            , fields
                [ ("AreaBasis", ExportField)
                , ("CustomBasis", ExportField)
                , ("HeadcountBasis", ExportField)
                , ("SalesBasis", ExportField)
                , ("WorkHoursBasis", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Budget.Budget"
            , fields
                [ ("budgetEditions", ExportField)
                , ("budgetFiscalYear", ExportField)
                , ("budgetId", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Budget.BudgetCellKey"
            , fields
                [ ("bcAccount", ExportField)
                , ("bcPeriod", ExportField)
                , ("bcTags", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Budget.BudgetEdition"
            , fields
                [ ("beCells", ExportField)
                , ("beLabel", ExportField)
                , ("beReason", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Schedule.DayOfMonth"
            , fields
                [ ("EndOfMonth", ExportField)
                , ("MonthDay", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Department.Department"
            , fields
                [ ("departmentClosedOn", ExportField)
                , ("departmentContent", ExportField)
                , ("departmentId", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Department.DepartmentInput"
            , fields
                [ ("departmentCode", ExportField)
                , ("departmentName", ExportField)
                , ("departmentOpenedOn", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Dimension.Dimension"
            , fields
                [ ("dimensionId", ExportField)
                , ("dimensionName", ExportField)
                , ("dimensionStatus", ExportField)
                , ("dimensionValues", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Dimension.DimensionStatus"
            , fields
                [ ("DimensionActive", ExportField)
                , ("DimensionInactive", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Dimension.DimensionValue"
            , fields
                [ ("validFrom", ExportField)
                , ("validTo", ExportField)
                , ("valueCode", ExportField)
                , ("valueId", ExportField)
                , ("valueName", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Hierarchy.HierarchyVersion"
            , fields
                [ ("hierarchyEffectiveFrom", ExportField)
                , ("hierarchyParents", ExportField)
                , ("hierarchyReason", ExportField)
                ]
            )
        ,
            ( "Domain.Management.State.ManagementState"
            , fields
                [ ("allocations", ExportField)
                , ("budgets", ExportField)
                , ("departments", ExportField)
                , ("dimensions", ExportField)
                , ("hierarchy", ExportField)
                , ("recurring", ExportField)
                , ("tagHistoryRev", ExportField)
                , ("tagOverrides", ExportField)
                , ("withdrawn", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Recurring.RecurringInput"
            , fields
                [ ("riAmounts", ExportField)
                , ("riDescription", ExportField)
                , ("riEndsOn", ExportField)
                , ("riSchedule", ExportField)
                , ("riStartsOn", ExportField)
                , ("riTemplate", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Recurring.RecurringStatus"
            , fields
                [ ("RecurringActive", ExportField)
                , ("RecurringInactive", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Recurring.RecurringTransaction"
            , fields
                [ ("recurringContent", ExportField)
                , ("recurringId", ExportField)
                , ("recurringStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Schedule.Schedule"
            , fields
                [ ("Monthly", ExportField)
                , ("Yearly", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Event.TagReassignment"
            , fields
                [ ("tagAfter", ExportField)
                , ("tagBefore", ExportField)
                , ("tagEntry", ExportField)
                , ("tagLine", ExportField)
                , ("tagReason", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Tags.LineTags"
            , fields
                [ ("tagCustom", ExportField)
                , ("tagDepartment", ExportField)
                , ("tagOffice", ExportField)
                , ("tagTax", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Tags.LineTax"
            , fields
                [ ("lineTaxAmount", ExportField)
                , ("lineTaxInclusive", ExportField)
                , ("lineTaxTreatment", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Tags.PeriodKey"
            , fields
                [ ("PeriodKey", ExportField)
                ]
            )
        ,
            ( "Domain.Management.Tags.TaxTreatment"
            , fields
                [ ("ExportExempt", ExportField)
                , ("NonTaxable", ExportField)
                , ("NotSubjectToTax", ExportField)
                , ("Taxable10", ExportField)
                , ("Taxable8", ExportField)
                ]
            )
        ,
            ( "Domain.Master.Counterparty.InvoiceRegistrationNumber"
            , fields
                [ ("InvoiceRegistrationNumber", ExportField)
                ]
            )
        ,
            ( "Domain.Master.JournalTemplate.JournalTemplate"
            , fields
                [ ("journalTemplateContent", ExportField)
                , ("journalTemplateId", ExportField)
                , ("journalTemplateStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Master.JournalTemplate.JournalTemplateInput"
            , fields
                [ ("jtDescription", ExportField)
                , ("jtLines", ExportField)
                , ("jtName", ExportField)
                , ("jtSearchTerms", ExportField)
                ]
            )
        ,
            ( "Domain.Master.JournalTemplate.JournalTemplateState"
            , fields
                [ ("JournalTemplateState", ExportField)
                ]
            )
        ,
            ( "Domain.Master.JournalTemplate.JournalTemplateStatus"
            , fields
                [ ("Active", ExportField)
                , ("Inactive", ExportField)
                ]
            )
        ,
            ( "Domain.Master.JournalTemplate.TemplateLine"
            , fields
                [ ("tlAccount", ExportField)
                , ("tlAmount", ExportField)
                , ("tlCounterparty", ExportField)
                , ("tlSide", ExportField)
                , ("tlSubaccount", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.State.Invite"
            , fields
                [ ("inviteExpiresAt", ExportField)
                , ("inviteIdOf", ExportField)
                , ("inviteInviter", ExportField)
                , ("inviteOutcome", ExportField)
                , ("inviteSecretHash", WithheldAuthentication)
                ]
            )
        ,
            ( "Domain.Membership.State.InviteOutcome"
            , fields
                [ ("InviteInvalidated", ExportField)
                , ("InvitePending", ExportField)
                , ("InviteUsed", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Member.Member"
            , fields
                [ ("memberExchangeKey", ExportField)
                , ("memberGrantedAt", ExportField)
                , ("memberPeer", ExportField)
                , ("memberRevokedAt", ExportField)
                , ("memberRoles", ExportField)
                , ("memberSigningKey", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Key.MemberExchangeKey"
            , fields
                [ ("MemberExchangeKey", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Member.MemberRole"
            , fields
                [ ("Bookkeeper", ExportField)
                , ("Owner", ExportField)
                , ("Viewer", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Key.MemberSigningKey"
            , fields
                [ ("MemberSigningKey", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.State.MembershipState"
            , fields
                [ ("membershipOrg", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.State.Organization"
            , fields
                [ ("organizationDataKeyVersion", ExportField)
                , ("organizationEpoch", ExportField)
                , ("organizationId", ExportField)
                , ("organizationInvites", ExportField)
                , ("organizationMembers", ExportField)
                , ("organizationRoot", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Key.OrganizationRootKey"
            , fields
                [ ("OrganizationRootKey", ExportField)
                ]
            )
        ,
            ( "Domain.Membership.Member.Revocation"
            , fields
                [ ("RevocationUnrecorded", ExportField)
                , ("RevokedByRecovery", ExportField)
                , ("RevokedFor", ExportField)
                ]
            )
        ,
            ( "Domain.Period.FiscalYear.FiscalYear"
            , fields
                [ ("fiscalYearId", ExportField)
                , ("periods", ExportField)
                , ("yearEnd", ExportField)
                , ("yearStart", ExportField)
                ]
            )
        ,
            ( "Domain.Period.FiscalYear.FiscalYearId"
            , fields
                [ ("FiscalYearId", ExportField)
                ]
            )
        ,
            ( "Domain.Period.FiscalYear.FiscalYearState"
            , fields
                [ ("FiscalYearState", ExportField)
                ]
            )
        ,
            ( "Domain.Period.FiscalYear.Period"
            , fields
                [ ("periodEnd", ExportField)
                , ("periodId", ExportField)
                , ("periodStart", ExportField)
                ]
            )
        ,
            ( "Domain.Period.FiscalYear.PeriodId"
            , fields
                [ ("PeriodId", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.DecisionRule"
            , fields
                [ ("drAutoConfirm", ExportField)
                , ("drId", ExportField)
                , ("drPropose", ExportField)
                , ("drVersion", ExportField)
                , ("drWhen", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.DepreciationDefaults"
            , fields
                [ ("DepreciationDefaults", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.DepreciationMethod"
            , fields
                [ ("StraightLine", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.DepreciationStart"
            , fields
                [ ("FromAvailableMonth", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.EvidenceRule"
            , fields
                [ ("requiresManualFactEvidence", ExportField)
                , ("requiresManualJournalEvidence", ExportField)
                , ("requiresOpeningEvidence", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.MeasurementBasis"
            , fields
                [ ("HistoricalCost", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.PolicyContent"
            , fields
                [ ("capitalizationThreshold", ExportField)
                , ("depreciationDefaults", ExportField)
                , ("evidenceRule", ExportField)
                , ("measurementBasis", ExportField)
                , ("policyRounding", ExportField)
                , ("policyRules", ExportField)
                , ("policyTransition", ExportField)
                , ("standardReferences", ExportField)
                , ("supportedTreatments", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.PolicyState"
            , fields
                [ ("PolicyState", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.PolicyTransition"
            , fields
                [ ("Prospective", ExportField)
                , ("Retrospective", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.PolicyVersion"
            , fields
                [ ("PolicyVersion", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.RuleCondition"
            , fields
                [ ("rcCounterparty", ExportField)
                , ("rcDescriptionContains", ExportField)
                , ("rcFactKind", ExportField)
                , ("rcMaxAmount", ExportField)
                , ("rcMinAmount", ExportField)
                , ("rcSourceAccount", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.RuleLineTemplate"
            , fields
                [ ("rltAccount", ExportField)
                , ("rltShare", ExportField)
                , ("rltSide", ExportField)
                , ("rltSubaccount", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.RuleOutcome"
            , fields
                [ ("roLines", ExportField)
                , ("roTreatment", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.StandardRef"
            , fields
                [ ("ConceptualFramework", ExportField)
                , ("IAS1", ExportField)
                , ("IAS16", ExportField)
                , ("IAS8", ExportField)
                , ("IFRS15", ExportField)
                ]
            )
        ,
            ( "Domain.Policy.Treatment"
            , fields
                [ ("Borrow", ExportField)
                , ("CapitalizePPE", ExportField)
                , ("Depreciate", ExportField)
                , ("Dispose", ExportField)
                , ("Expense", ExportField)
                , ("NoEntry", ExportField)
                , ("OtherTreatment", ExportField)
                , ("OwnerEquity", ExportField)
                , ("RecognizePayable", ExportField)
                , ("RecognizeReceivable", ExportField)
                , ("RecognizeRevenue", ExportField)
                , ("Repay", ExportField)
                , ("SettleOpenItem", ExportField)
                , ("TransferFunds", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Classification.Classification"
            , fields
                [ ("classificationBasis", ExportField)
                , ("classifiedProfile", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Classification.ClassificationBasis"
            , fields
                [ ("ClassifiedByUser", ExportField)
                , ("DerivedFromAcquisition", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Classification.PreservationProfile"
            , fields
                [ ("ElectronicBookPreservation", ExportField)
                , ("ElectronicTransactionPreservation", ExportField)
                , ("NonStatutoryReference", ExportField)
                , ("PendingClassification", ExportField)
                , ("ScannerPreservation", ExportField)
                , ("TaxDocumentPreservation", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.ComplianceAssessment"
            , fields
                [ ("complianceEvaluatedAt", ExportField)
                , ("complianceEvidence", ExportField)
                , ("complianceFindings", ExportField)
                , ("complianceId", ExportField)
                , ("complianceLocations", ExportField)
                , ("complianceResult", ExportField)
                , ("complianceRuleSet", ExportField)
                , ("complianceRules", ExportField)
                , ("complianceSupersedes", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.ComplianceResult"
            , fields
                [ ("Compliant", ExportField)
                , ("NeedsReview", ExportField)
                , ("NonCompliant", ExportField)
                , ("NotApplicable", ExportField)
                , ("NotEvaluated", ExportField)
                , ("PartiallyCompliant", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.Finding"
            , fields
                [ ("Satisfied", ExportField)
                , ("Undetermined", ExportField)
                , ("Unsatisfied", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.LocationFact"
            , fields
                [ ("factAvailability", ExportField)
                , ("factLocation", ExportField)
                , ("factObservedAt", ExportField)
                , ("factVerifiedAt", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.Problem"
            , fields
                [ ("BaseSalesExceed", ExportField)
                , ("BaseSalesUnknown", ExportField)
                , ("ColorScanRequired", ExportField)
                , ("ConditionDenied", ExportField)
                , ("ConditionUnanswered", ExportField)
                , ("DocumentClassUnknown", ExportField)
                , ("GradationTooLow", ExportField)
                , ("NoDeclaration", ExportField)
                , ("NoObligation", ExportField)
                , ("NoOriginalLocation", ExportField)
                , ("NoSearchCapability", ExportField)
                , ("NoTamperMeasure", ExportField)
                , ("NotEvaluatedByOwl", ExportField)
                , ("OriginalNotVerified", ExportField)
                , ("OriginalState", ExportField)
                , ("ResolutionTooLow", ExportField)
                , ("RetentionProblem", ExportField)
                , ("RuleProblem", ExportField)
                , ("ScanInfoMissing", ExportField)
                , ("ScanValueUnknown", ExportField)
                , ("TaxPeriodUnknown", ExportField)
                , ("Unclassified", ExportField)
                , ("UnexpectedRuleValue", ExportField)
                , ("UnrecognizedTamperMeasure", ExportField)
                , ("VerificationStale", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Compliance.Requirement"
            , fields
                [ ("ClassifiedRequirement", ExportField)
                , ("DeclaredCondition", ExportField)
                , ("ObligationRequirement", ExportField)
                , ("OriginalRequirement", ExportField)
                , ("ProfileRequirement", ExportField)
                , ("RetentionRequirement", ExportField)
                , ("RuleRequirement", ExportField)
                , ("ScannerClassRequirement", ExportField)
                , ("ScannerGradationRequirement", ExportField)
                , ("ScannerResolutionRequirement", ExportField)
                , ("SearchRequirement", ExportField)
                , ("TamperRequirement", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Measure.MeasureKind"
            , fields
                [ ("AccessTested", ExportField)
                , ("BackupVerified", ExportField)
                , ("CorrectionRecorded", ExportField)
                , ("DeletionPrevented", ExportField)
                , ("ExportedForInspection", ExportField)
                , ("IntegrityVerified", ExportField)
                , ("OriginalCaptured", ExportField)
                , ("OriginalStored", ExportField)
                , ("SearchIndexBuilt", ExportField)
                , ("StorageRetentionConfigured", ExportField)
                , ("TamperPrevention", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Measure.PreservationRecord"
            , fields
                [ ("recordDetail", ExportField)
                , ("recordEvidence", ExportField)
                , ("recordId", ExportField)
                , ("recordLocation", ExportField)
                , ("recordMeasure", ExportField)
                , ("recordObligation", ExportField)
                , ("recordPerformedAt", ExportField)
                , ("recordPerformedBy", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Measure.TamperMeasure"
            , fields
                [ ("CorrectionHistorySystem", ExportField)
                , ("OtherMeasure", ExportField)
                , ("ProcessingRegulation", ExportField)
                , ("SpecifiedRecordSystem", ExportField)
                , ("TimestampApplied", ExportField)
                , ("TimestampReceived", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Obligation.ObligationInput"
            , fields
                [ ("obligationBaseDay", ExportField)
                , ("obligationCategory", ExportField)
                , ("obligationDeductionClaimed", ExportField)
                , ("obligationLossYear", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Obligation.ObligationStatus"
            , fields
                [ ("ActiveObligation", ExportField)
                , ("Released", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Obligation.PreservationObligation"
            , fields
                [ ("storedEvidence", ExportField)
                , ("storedInput", ExportField)
                , ("storedObligationId", ExportField)
                , ("storedPeriod", ExportField)
                , ("storedRetention", ExportField)
                , ("storedStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Obligation.RetentionRecord"
            , fields
                [ ("recordedInput", ExportField)
                , ("recordedReason", ExportField)
                , ("recordedResult", ExportField)
                , ("recordedRuleSet", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Practice.PracticeDeclaration"
            , fields
                [ ("declaredAnswers", ExportField)
                , ("declaredArrangement", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Practice.SearchArrangement"
            , fields
                [ ("GraceMeasure", ExportField)
                , ("OrganizedPaperOutput", ExportField)
                , ("OtherException", ExportField)
                , ("SalesThresholdExemption", ExportField)
                , ("SearchFunction", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.PreservationState"
            , fields
                [ ("assessments", ExportField)
                , ("assessmentsByEvidence", ExportField)
                , ("classifications", ExportField)
                , ("declarations", ExportField)
                , ("obligations", ExportField)
                , ("obligationsByEvidence", ExportField)
                , ("records", ExportField)
                , ("recordsByEvidence", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Retention.DocumentCategory"
            , fields
                [ ("CashTransactionDocuments", ExportField)
                , ("FinancialStatements", ExportField)
                , ("OtherBooks", ExportField)
                , ("OtherDocuments", ExportField)
                , ("RelatedPartySpecifiedMatters", ExportField)
                , ("StatutoryBooks", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Retention.RetentionComponent"
            , fields
                [ ("componentBasis", ExportField)
                , ("componentStart", ExportField)
                , ("componentUntil", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Retention.RetentionGap"
            , fields
                [ ("BaseDayOutsidePeriod", ExportField)
                , ("BaseDayUnknown", ExportField)
                , ("DeductionUnknown", ExportField)
                , ("LossYearUnknown", ExportField)
                , ("RetentionRuleUnavailable", ExportField)
                , ("UnexpectedRetentionValue", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Retention.RetentionInput"
            , fields
                [ ("retentionBaseDay", ExportField)
                , ("retentionBusinessYear", ExportField)
                , ("retentionCategory", ExportField)
                , ("retentionConsumptionTaxPeriod", ExportField)
                , ("retentionDeductionClaimed", ExportField)
                , ("retentionFiling", ExportField)
                , ("retentionFilingExtension", ExportField)
                , ("retentionLossYear", ExportField)
                , ("retentionTaxpayer", ExportField)
                ]
            )
        ,
            ( "Domain.Preservation.Retention.RetentionResult"
            , fields
                [ ("retentionComponents", ExportField)
                , ("retentionGaps", ExportField)
                ]
            )
        ,
            ( "Domain.ProductionProject.ProductionCost"
            , fields
                [ ("costAmount", ExportField)
                , ("costNote", ExportField)
                , ("costOn", ExportField)
                ]
            )
        ,
            ( "Domain.ProductionProject.ProductionProject"
            , fields
                [ ("productionCostsOf", ExportField)
                , ("productionProjectIdOf", ExportField)
                , ("productionProjectInputOf", ExportField)
                , ("projectStateOf", ExportField)
                ]
            )
        ,
            ( "Domain.ProductionProject.ProductionProjectInput"
            , fields
                [ ("projectStartedOn", ExportField)
                , ("projectTitle", ExportField)
                ]
            )
        ,
            ( "Domain.ProductionProject.ProductionProjectState"
            , fields
                [ ("ProductionProjectState", ExportField)
                ]
            )
        ,
            ( "Domain.ProductionProject.ProjectStateKind"
            , fields
                [ ("Abandoned", ExportField)
                , ("Completed", ExportField)
                , ("Producing", ExportField)
                , ("Released", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Pair.DifferenceKind"
            , fields
                [ ("ExternalError", ExportField)
                , ("OtherDifference", ExportField)
                , ("TimingDifference", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Pair.Justification"
            , fields
                [ ("Justification", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Record.ManualBalance"
            , fields
                [ ("ManualBalance", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Pair.Pair"
            , fields
                [ ("Pair", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Pair.PairBasis"
            , fields
                [ ("ManuallyPaired", ExportField)
                , ("ViaTrace", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Record.RecResult"
            , fields
                [ ("coverageGaps", ExportField)
                , ("difference", ExportField)
                , ("ledgerBalance", ExportField)
                , ("statementBalance", ExportField)
                , ("unexplained", ExportField)
                , ("unmatchedLines", ExportField)
                , ("unmatchedObservations", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Record.Reconciliation"
            , fields
                [ ("recAccount", ExportField)
                , ("recCoverage", ExportField)
                , ("recId", ExportField)
                , ("recJustifications", ExportField)
                , ("recManualBalance", ExportField)
                , ("recPairs", ExportField)
                , ("recReplaces", ExportField)
                , ("recSide", ExportField)
                , ("recSources", ExportField)
                , ("recStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.State.ReconciliationState"
            , fields
                [ ("ReconciliationState", ExportField)
                ]
            )
        ,
            ( "Domain.Reconciliation.Record.ReconciliationStatus"
            , fields
                [ ("ReconciliationConfirmedStatus", ExportField)
                , ("ReconciliationDraft", ExportField)
                , ("ReconciliationSupersededStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Redaction.RedactionState"
            , fields
                [ ("originalsRedacted", ExportField)
                , ("valuesRedacted", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.EstimateMethod"
            , fields
                [ ("ExpectedValue", ExportField)
                , ("MostLikelyAmount", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.RoyaltyEstimate"
            , fields
                [ ("royaltyEstimateIdOf", ExportField)
                , ("royaltyEstimateInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.RoyaltyEstimateInput"
            , fields
                [ ("estimateAmount", ExportField)
                , ("estimateBasis", ExportField)
                , ("estimateConstrainedAmount", ExportField)
                , ("estimateConstraintReason", ExportField)
                , ("estimateContract", ExportField)
                , ("estimateMethod", ExportField)
                , ("estimatePeriodEnd", ExportField)
                , ("estimatePeriodStart", ExportField)
                , ("estimateRecordedOn", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.RoyaltyReport"
            , fields
                [ ("royaltyReportIdOf", ExportField)
                , ("royaltyReportInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.RoyaltyReportInput"
            , fields
                [ ("reportAmount", ExportField)
                , ("reportContract", ExportField)
                , ("reportNote", ExportField)
                , ("reportPeriodEnd", ExportField)
                , ("reportPeriodStart", ExportField)
                , ("reportReportedOn", ExportField)
                ]
            )
        ,
            ( "Domain.Royalty.RoyaltyState"
            , fields
                [ ("royaltyEstimates", ExportField)
                , ("royaltyReports", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Actor.Actor"
            , fields
                [ ("Rule", ExportField)
                , ("System", ExportField)
                , ("User", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Change.ChangeCategory"
            , fields
                [ ("ErrorCorrection", ExportField)
                , ("EstimateChange", ExportField)
                , ("NotAnAccountingChange", ExportField)
                , ("PolicyChange", ExportField)
                , ("PresentationChange", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Check.CheckResult"
            , fields
                [ ("checkFindings", ExportField)
                , ("checkId", ExportField)
                , ("checkStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Check.CheckStatus"
            , fields
                [ ("Error", ExportField)
                , ("Info", ExportField)
                , ("NotApplicable", ExportField)
                , ("NotChecked", ExportField)
                , ("Passed", ExportField)
                , ("Warning", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Check.Finding"
            , fields
                [ ("Finding", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.DateRange.DateRange"
            , fields
                [ ("DateRange", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Digest.Algorithm"
            , fields
                [ ("Sha256", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Digest.Digest"
            , fields
                [ ("digestAlg", ExportField)
                , ("digestHex", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Epoch.Epoch"
            , fields
                [ ("Epoch", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Id.Id"
            , fields
                [ ("Id", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Id.LineId"
            , fields
                [ ("LineId", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Id.PolicyId"
            , fields
                [ ("PolicyId", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Id.PolicyRef"
            , fields
                [ ("PolicyRef", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Money.Money"
            , fields
                [ ("currency", ExportField)
                , ("minor", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Money.Positive"
            , fields
                [ ("Positive", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Money.RoundingMethod"
            , fields
                [ ("Down", ExportField)
                , ("HalfEven", ExportField)
                , ("HalfUp", ExportField)
                , ("Up", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Money.RoundingResult"
            , fields
                [ ("exact", ExportField)
                , ("method", ExportField)
                , ("rounded", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Reason.Reason"
            , fields
                [ ("Reason", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Ref.EntityRef"
            , fields
                [ ("RefAccount", ExportField)
                , ("RefAssessment", ExportField)
                , ("RefClearing", ExportField)
                , ("RefClose", ExportField)
                , ("RefCounterparty", ExportField)
                , ("RefDecision", ExportField)
                , ("RefEvidence", ExportField)
                , ("RefFact", ExportField)
                , ("RefImport", ExportField)
                , ("RefJournal", ExportField)
                , ("RefLine", ExportField)
                , ("RefObservation", ExportField)
                , ("RefOffice", ExportField)
                , ("RefPolicy", ExportField)
                , ("RefReconciliation", ExportField)
                , ("RefReport", ExportField)
                , ("RefResource", ExportField)
                , ("RefSubaccount", ExportField)
                ]
            )
        ,
            ( "Domain.Storage.Location.Availability"
            , fields
                [ ("Claimed", ExportField)
                , ("Corrupted", ExportField)
                , ("Missing", ExportField)
                , ("Offline", ExportField)
                , ("Online", ExportField)
                , ("Unknown", ExportField)
                , ("Unreachable", ExportField)
                , ("Verified", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.DeductionEligibility"
            , fields
                [ ("DeductionEligible", ExportField)
                , ("DeductionNeedsReview", ExportField)
                , ("DeductionNotApplicable", ExportField)
                , ("DeductionNotEligible", ExportField)
                , ("DeductionNotEvaluated", ExportField)
                , ("DeductionPartial", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Registration.RegistrationCheck"
            , fields
                [ ("checkCheckedAt", ExportField)
                , ("checkCounterparty", ExportField)
                , ("checkFormatValid", ExportField)
                , ("checkId", ExportField)
                , ("checkNumber", ExportField)
                , ("checkSource", ExportField)
                , ("checkStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Registration.RegistrationStanding"
            , fields
                [ ("StandingNotRegistered", ExportField)
                , ("StandingRegistered", ExportField)
                , ("StandingUnknown", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Registration.RegistrationStatus"
            , fields
                [ ("RegistrationActive", ExportField)
                , ("RegistrationInactive", ExportField)
                , ("RegistrationUnknown", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.TaxAssessment"
            , fields
                [ ("storedBasis", ExportField)
                , ("storedCalculation", ExportField)
                , ("storedDeduction", ExportField)
                , ("storedDeductionRules", ExportField)
                , ("storedEvaluatedAt", ExportField)
                , ("storedId", ExportField)
                , ("storedInput", ExportField)
                , ("storedOpenConditions", ExportField)
                , ("storedRegistration", ExportField)
                , ("storedRules", ExportField)
                , ("storedStatus", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.TaxAssessmentInput"
            , fields
                [ ("taxAmount", ExportField)
                , ("taxAmountIncludedTotal", ExportField)
                , ("taxAnswers", ExportField)
                , ("taxCategory", ExportField)
                , ("taxCounterparty", ExportField)
                , ("taxEvidence", ExportField)
                , ("taxPeriod", ExportField)
                , ("taxRate", ExportField)
                , ("taxRule", ExportField)
                , ("taxSubject", ExportField)
                , ("taxSupplierTotal", ExportField)
                , ("taxTransactionDay", ExportField)
                , ("taxableAmount", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.TaxAssessmentStatus"
            , fields
                [ ("CurrentAssessment", ExportField)
                , ("Superseded", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.TaxBasis"
            , fields
                [ ("NoRuleBasis", ExportField)
                , ("RuleBasis", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.Assessment.TaxCategory"
            , fields
                [ ("ExportExempt", ExportField)
                , ("NonTaxable", ExportField)
                , ("NotSubjectToTax", ExportField)
                , ("Taxable", ExportField)
                ]
            )
        ,
            ( "Domain.Tax.State.TaxState"
            , fields
                [ ("assessments", ExportField)
                , ("bySubject", ExportField)
                , ("registrationChecks", ExportField)
                ]
            )
        ,
            ( "Domain.TaxReturn.FilingDifference"
            , fields
                [ ("differenceBookAmount", ExportField)
                , ("differenceFiledAmount", ExportField)
                , ("differenceLabel", ExportField)
                , ("differenceNote", ExportField)
                ]
            )
        ,
            ( "Domain.TaxReturn.FilingKind"
            , fields
                [ ("AmendedReturn", ExportField)
                , ("CorrectionByAuthority", ExportField)
                , ("InitialReturn", ExportField)
                ]
            )
        ,
            ( "Domain.TaxReturn.TaxReturn"
            , fields
                [ ("taxReturnIdOf", ExportField)
                , ("taxReturnInputOf", ExportField)
                ]
            )
        ,
            ( "Domain.TaxReturn.TaxReturnInput"
            , fields
                [ ("returnAmends", ExportField)
                , ("returnDifferences", ExportField)
                , ("returnFiledOn", ExportField)
                , ("returnKind", ExportField)
                , ("returnKindLabel", ExportField)
                , ("returnPeriod", ExportField)
                , ("returnReason", ExportField)
                ]
            )
        ,
            ( "Domain.TaxReturn.TaxReturnState"
            , fields
                [ ("TaxReturnState", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Jurisdiction"
            , fields
                [ ("JP", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.ConsumptionTaxMethod"
            , fields
                [ ("GeneralTaxation", ExportField)
                , ("SimplifiedTaxation", ExportField)
                , ("SpecialThreeTenths", ExportField)
                , ("SpecialTwoTenths", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.MethodEligibility"
            , fields
                [ ("Eligible", ExportField)
                , ("MethodNeedsReview", ExportField)
                , ("NotEligible", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.MethodSelection"
            , fields
                [ ("selectedMethod", ExportField)
                , ("selectionAnswers", ExportField)
                , ("selectionAppliedOn", ExportField)
                , ("selectionElection", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.TaxPeriodMethod"
            , fields
                [ ("methodEligibility", ExportField)
                , ("methodPeriod", ExportField)
                , ("methodRules", ExportField)
                , ("methodSelection", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.Unmet"
            , fields
                [ ("ConditionNotMet", ExportField)
                , ("ExceedsLimit", ExportField)
                , ("ExemptForPeriod", ExportField)
                , ("InvoiceNotRegistered", ExportField)
                , ("NotForTaxpayerType", ExportField)
                , ("OutsideApplicablePeriod", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Method.Unresolved"
            , fields
                [ ("BaseTaxableSalesUnknown", ExportField)
                , ("ConditionUnanswered", ExportField)
                , ("RuleUnavailable", ExportField)
                , ("UnexpectedRuleValue", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Profile.Filing"
            , fields
                [ ("BlueReturn", ExportField)
                , ("WhiteReturn", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Profile.InvoiceRegistration"
            , fields
                [ ("NotRegistered", ExportField)
                , ("Registered", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Profile.PeriodProfile"
            , fields
                [ ("profileBaseSales", ExportField)
                , ("profileBaseTaxableSales", ExportField)
                , ("profileConsumptionTax", ExportField)
                , ("profileFiling", ExportField)
                , ("profileFilingExtension", ExportField)
                , ("profileFiscalYear", ExportField)
                , ("profileInvoice", ExportField)
                , ("profilePeriod", ExportField)
                , ("profileRange", ExportField)
                , ("profileRules", ExportField)
                , ("profileTaxpayerType", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Profile.ProfileRecord"
            , fields
                [ ("recordedCorrection", ExportField)
                , ("recordedProfile", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Profile.TaxPeriodId"
            , fields
                [ ("TaxPeriodId", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.Taxpayer"
            , fields
                [ ("storedContent", ExportField)
                , ("storedMethods", ExportField)
                , ("storedProfiles", ExportField)
                , ("storedTaxpayerId", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.TaxpayerInput"
            , fields
                [ ("businessName", ExportField)
                , ("jurisdiction", ExportField)
                , ("legalName", ExportField)
                ]
            )
        ,
            ( "Domain.Taxpayer.TaxpayerState"
            , fields
                [ ("TaxpayerState", ExportField)
                ]
            )
        ,
            ( "GHC.Internal.Base.NonEmpty"
            , fields
                [ (":|", ExportField)
                ]
            )
        ,
            ( "GHC.Internal.Data.Either.Either"
            , fields
                [ ("Left", ExportField)
                , ("Right", ExportField)
                ]
            )
        ,
            ( "Domain.Shared.Money.Currency"
            , fields
                [ ("JPY", ExportField)
                ]
            )
        ,
            ( "GHC.Real.Ratio"
            , fields
                [ (":%", ExportField)
                ]
            )
        ]
    where
        fields = Map.fromList
