-- | 評価の判断の失敗（設計書 6.17.4）。
module Domain.Assessment.Error
    ( AssessmentError (..)
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Assessment.Entity
import Domain.Fact (FactError)
import Domain.Shared.Ref (EntityRef)


data AssessmentError
    = InvalidSubject EntityRef
    | KnowledgeError FactError
    | InformationDidNotExist
    | ConflictsWithReportStage
    | InvalidErrorAssessment AssessmentId
    | DuplicateAssessment AssessmentId
    | UnknownAssessment AssessmentId
    | WrongAssessmentStatus AssessmentId
    deriving stock (Data, Eq, Generic, Show)
