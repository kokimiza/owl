-- | 誤謬と重要性の評価の記録（設計書 6.17.4）。
module Domain.Assessment.Entity
    ( AssessmentId
    , Answer (..)
    , ErrorConclusion (..)
    , Materiality (..)
    , FactorKind (..)
    , QualitativeFactor (..)
    , Measure (..)
    , measureRatio
    , ReportStage (..)
    , AffectedPeriod (..)
    , ContentInput (..)
    , AssessmentContent (..)
    , AssessmentInput (..)
    , AssessmentStatus (..)
    , Assessment (..)
    , assessmentId
    , assessmentContent
    , assessmentPeriods
    , assessmentReason
    , assessmentStandards
    , assessmentActor
    , assessmentDay
    , assessmentPolicy
    , assessmentStatus
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Fact (KnowledgeInput, KnownOn)
import Domain.Period.FiscalYear (PeriodId)
import Domain.Policy (StandardRef)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id
import Domain.Shared.Money (Money, minor)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)


type AssessmentId = Id 'KAssessment


data Answer = Yes Reason | No Reason | Undetermined Reason
    deriving stock (Data, Eq, Generic, Show)


data ErrorConclusion = PriorPeriodError | CurrentPeriodError | NotAnError
    deriving stock (Data, Eq, Generic, Show)


data Materiality = Material | NotMaterial
    deriving stock (Data, Eq, Generic, Show)


data FactorKind
    = TurnsProfitIntoLoss
    | ChangesTrend
    | Fraud
    | LegalViolation
    | RelatedParty
    | EarningsManagement
    | AffectsUsersDecisions
    | OtherFactor Text
    deriving stock (Data, Eq, Generic, Show)


data QualitativeFactor = QualitativeFactor FactorKind Bool Text
    deriving stock (Data, Eq, Generic, Show)


data Measure = Measure Text Money Text Money
    deriving stock (Data, Eq, Generic, Show)


measureRatio :: Measure -> Maybe Rational
measureRatio (Measure _ amount _ benchmark)
    | minor benchmark == 0 = Nothing
    | otherwise = Just (minor amount % minor benchmark)


data ReportStage = Finalized | Approved | Issued
    deriving stock (Data, Eq, Generic, Ord, Show)


data AffectedPeriod = AffectedPeriod {
    affectedPeriod :: PeriodId
    , closedBy :: Maybe (Id 'KClose)
    , reportedIn :: [(Id 'KReport, ReportStage)]
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data ContentInput
    = ErrorInput (NonEmpty EntityRef) KnowledgeInput Answer Answer Answer ErrorConclusion
    | MaterialityInput (NonEmpty AssessmentId) [AssessmentId] [Measure] [QualitativeFactor] Materiality
    deriving stock (Data, Eq, Generic, Show)


data AssessmentContent
    = ErrorContent (NonEmpty EntityRef) KnownOn Answer Answer Answer ErrorConclusion [AffectedPeriod]
    | MaterialityContent (NonEmpty AssessmentId) [AssessmentId] [Measure] [QualitativeFactor] Materiality
    deriving stock (Data, Eq, Generic, Show)


data AssessmentInput = AssessmentInput ContentInput Reason [StandardRef] Actor Day
    deriving stock (Data, Eq, Generic, Show)


data AssessmentStatus = Proposed | Confirmed | Withdrawn Reason | Superseded AssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


data Assessment
    = Assessment
        AssessmentId
        AssessmentContent
        Reason
        [StandardRef]
        Actor
        Day
        (Maybe PolicyRef)
        AssessmentStatus
    deriving stock (Data, Eq, Generic, Show)


assessmentId :: Assessment -> AssessmentId
assessmentId (Assessment i _ _ _ _ _ _ _) = i


assessmentContent :: Assessment -> AssessmentContent
assessmentContent (Assessment _ c _ _ _ _ _ _) = c


assessmentPeriods :: Assessment -> [AffectedPeriod]
assessmentPeriods a = case assessmentContent a of
    ErrorContent _ _ _ _ _ _ ps -> ps
    MaterialityContent {} -> []


assessmentReason :: Assessment -> Reason
assessmentReason (Assessment _ _ why _ _ _ _ _) = why


assessmentStandards :: Assessment -> [StandardRef]
assessmentStandards (Assessment _ _ _ refs _ _ _ _) = refs


assessmentActor :: Assessment -> Actor
assessmentActor (Assessment _ _ _ _ actor _ _ _) = actor


assessmentDay :: Assessment -> Day
assessmentDay (Assessment _ _ _ _ _ date _ _) = date


assessmentPolicy :: Assessment -> Maybe PolicyRef
assessmentPolicy (Assessment _ _ _ _ _ _ p _) = p


assessmentStatus :: Assessment -> AssessmentStatus
assessmentStatus (Assessment _ _ _ _ _ _ _ s) = s
