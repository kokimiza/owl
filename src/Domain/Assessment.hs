-- | 誤謬と重要性の評価（設計書 6.17.4）。
module Domain.Assessment
    ( AssessmentId
    , Assessment
    , AssessmentState
    , AssessmentContext (..)
    , AssessmentInput (..)
    , ContentInput (..)
    , AssessmentContent (..)
    , Answer (..)
    , ErrorConclusion (..)
    , Materiality (..)
    , Measure (..)
    , measureRatio
    , FactorKind (..)
    , QualitativeFactor (..)
    , AffectedPeriod (..)
    , ReportStage (..)
    , AssessmentStatus (..)
    , AssessmentCommand (..)
    , AssessmentEvent (..)
    , AssessmentError (..)
    , emptyAssessments
    , findAssessment
    , allAssessments
    , assessmentId
    , assessmentContent
    , assessmentPeriods
    , assessmentStatus
    , assessmentPolicy
    , assessmentReason
    , assessmentActor
    , assessmentDay
    , assessmentStandards
    , withoutSupersessions
    , isConfirmedError
    , staleMateriality
    , priorPeriodErrorsWithoutMateriality
    , materialPriorPeriodErrors
    , judgedPriorPeriodErrors
    , decide
    , receive
    , validateSupersession
    , applyEvent
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Assessment.AssessmentService
import Domain.Assessment.Entity
import Domain.Assessment.Error
import Domain.Assessment.State
import Domain.Shared.Reason (Reason)


data AssessmentCommand
    = ProposeAssessment AssessmentId AssessmentInput
    | ConfirmAssessment AssessmentId
    | WithdrawAssessment AssessmentId Reason
    | SupersedeAssessment AssessmentId AssessmentId AssessmentInput Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: AssessmentContext
    -> AssessmentCommand
    -> AssessmentState
    -> Either [AssessmentError] [AssessmentEvent]
decide ctx command state = case command of
    ProposeAssessment i input -> pure . AssessmentProposed <$> propose ctx i input state
    ConfirmAssessment i -> confirm ctx i state
    WithdrawAssessment i why -> [AssessmentWithdrawn i why] <$ requireStatus i Proposed state
    SupersedeAssessment old new input why -> supersede ctx old new input why state
