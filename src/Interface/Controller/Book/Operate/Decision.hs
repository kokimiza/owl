-- | 会計判断と評価の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Decision (decisionWrite) where

import Data.Foldable (toList)

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Assessment.SupersedeAssessment (supersedeAssessment)
import Application.Command.Assessment.WithdrawAssessment (withdrawAssessment)
import Application.Command.Decision.ConfirmDecision (confirmDecision)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Decision.WithdrawProposal (withdrawProposal)
import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentResponse (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentResponse (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentResponse (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentResponse (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionResponse (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionResponse (..))
import Application.Port.Decision.RecordDecision (RecordDecisionResponse (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionResponse (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Decision
import Interface.Controller.Book.Operate.Write


decisionWrite :: DecisionOperation -> Write
decisionWrite = \case
    RecordDecisionOp r ->
        Write
            (with recordDecision r)
            DecisionRecorded
            (\x -> responseRecordedDecision x : toList (responseRecordedEntry x))
            none
    ProposeDecisionOp r -> Write (with proposeDecision r) DecisionProposed (pure . responseProposedDecision) none
    ConfirmDecisionOp r ->
        Write
            (with confirmDecision r)
            DecisionConfirmed
            (\x -> responseConfirmedDecision x : toList (responseConfirmedEntry x))
            none
    SupersedeDecisionOp r ->
        Write
            (with supersedeDecision r)
            DecisionSuperseded
            (\x -> responseSupersedingDecision x : toList (responseSupersedingEntry x))
            none
    WithdrawProposalOp r -> Write (with withdrawProposal r) ProposalWithdrawn (pure . responseWithdrawnDecision) none
    ProposeAssessmentOp r ->
        Write (with proposeAssessment r) AssessmentProposed (pure . responseProposedAssessment) none
    ConfirmAssessmentOp r ->
        Write (with confirmAssessment r) AssessmentConfirmed (pure . responseConfirmedAssessment) none
    SupersedeAssessmentOp r ->
        Write (with supersedeAssessment r) AssessmentSuperseded (pure . responseSupersedingAssessment) none
    WithdrawAssessmentOp r ->
        Write (with withdrawAssessment r) AssessmentWithdrawn (pure . responseWithdrawnAssessment) none
