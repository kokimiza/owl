-- | 会計判断と評価の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Decision (DecisionOperation (..)) where

import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentRequest (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentRequest (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentRequest (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionRequest (..))
import Application.Port.Decision.RecordDecision (RecordDecisionRequest (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalRequest (..))


data DecisionOperation
    = RecordDecisionOp RecordDecisionRequest
    | ProposeDecisionOp ProposeDecisionRequest
    | ConfirmDecisionOp ConfirmDecisionRequest
    | SupersedeDecisionOp SupersedeDecisionRequest
    | WithdrawProposalOp WithdrawProposalRequest
    | ProposeAssessmentOp ProposeAssessmentRequest
    | ConfirmAssessmentOp ConfirmAssessmentRequest
    | SupersedeAssessmentOp SupersedeAssessmentRequest
    | WithdrawAssessmentOp WithdrawAssessmentRequest
    deriving stock (Eq, Show)
