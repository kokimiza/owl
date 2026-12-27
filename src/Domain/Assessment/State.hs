-- | 評価の状態・イベントと、確定した誤謬と重要性の導出（設計書 6.17.4）。
module Domain.Assessment.State
    ( AssessmentState (..)
    , emptyAssessments
    , findAssessment
    , allAssessments
    , AssessmentEvent (..)
    , withoutSupersessions
    , isConfirmedError
    , staleMateriality
    , priorPeriodErrorsWithoutMateriality
    , materialPriorPeriodErrors
    , judgedPriorPeriodErrors
    , priorPeriodErrors
    , materialityJudgements
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Assessment.Entity
import Domain.Shared.Id (PolicyRef)
import Domain.Shared.Reason (Reason)


newtype AssessmentState = AssessmentState (Map AssessmentId Assessment)
    deriving stock (Data, Eq, Generic, Show)


emptyAssessments :: AssessmentState
emptyAssessments = AssessmentState Map.empty


findAssessment :: AssessmentId -> AssessmentState -> Maybe Assessment
findAssessment i (AssessmentState m) = Map.lookup i m


allAssessments :: AssessmentState -> [Assessment]
allAssessments (AssessmentState m) = Map.elems m


{- | その評価が差し替えられていないものとして見た状態。

並行した差し替えを知らない人が見た評価を、求め直すのに使う。
-}
withoutSupersessions :: (AssessmentId -> Bool) -> AssessmentState -> AssessmentState
withoutSupersessions unknown (AssessmentState m) = AssessmentState (Map.mapWithKey seen m)
    where
        seen i a = case assessmentStatus a of
            Superseded _ _ | unknown i -> withStatus Confirmed a
            _ -> a


data AssessmentEvent
    = AssessmentProposed Assessment
    | -- | 確定した評価と、確定する人が評価した日に適用されると見た方針の版
      AssessmentConfirmed AssessmentId (Maybe PolicyRef)
    | AssessmentWithdrawn AssessmentId Reason
    | AssessmentSuperseded AssessmentId AssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


isConfirmedError :: AssessmentState -> AssessmentId -> Bool
isConfirmedError state i = case findAssessment i state of
    Just a
        | assessmentStatus a == Confirmed
        , ErrorContent _ _ _ _ _ conclusion _ <- assessmentContent a ->
            conclusion /= NotAnError
    _ -> False


staleMateriality :: AssessmentState -> [AssessmentId]
staleMateriality state =
    [ assessmentId a
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , MaterialityContent targets others _ _ _ <- [assessmentContent a]
    , any (not . isConfirmedError state) (toList targets <> others)
    ]


-- | 重要性の判断がない、確定した過年度誤謬の評価（CHK-CHG-02）。
priorPeriodErrorsWithoutMateriality :: AssessmentState -> [AssessmentId]
priorPeriodErrorsWithoutMateriality state =
    [i | i <- priorPeriodErrors state, i `notElem` [t | (t, _) <- materialityJudgements state]]


-- | 重要と判断した、確定した過年度誤謬の評価（CHK-CHG-01）。
materialPriorPeriodErrors :: AssessmentState -> [AssessmentId]
materialPriorPeriodErrors state =
    [i | i <- priorPeriodErrors state, (i, Material) `elem` materialityJudgements state]


-- | 重要性の判断がある、確定した過年度誤謬の評価。修正再表示の前提（6.17.8）で、結論は問わない。
judgedPriorPeriodErrors :: AssessmentState -> [AssessmentId]
judgedPriorPeriodErrors state =
    [i | i <- priorPeriodErrors state, i `elem` map fst (materialityJudgements state)]


priorPeriodErrors :: AssessmentState -> [AssessmentId]
priorPeriodErrors state =
    [ assessmentId a
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , ErrorContent _ _ _ _ _ PriorPeriodError _ <- [assessmentContent a]
    ]


-- | 確定した重要性の判断の対象と結論。
materialityJudgements :: AssessmentState -> [(AssessmentId, Materiality)]
materialityJudgements state =
    [ (t, conclusion)
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , MaterialityContent targets _ _ _ conclusion <- [assessmentContent a]
    , t <- toList targets
    ]


applyEvent :: AssessmentState -> AssessmentEvent -> AssessmentState
applyEvent (AssessmentState m) event = AssessmentState $ case event of
    AssessmentProposed a -> Map.insert (assessmentId a) a m
    AssessmentConfirmed i _ -> status i Confirmed
    AssessmentWithdrawn i why -> status i (Withdrawn why)
    AssessmentSuperseded i replacement why -> status i (Superseded replacement why)
    where
        status i s = Map.adjust (withStatus s) i m


withStatus :: AssessmentStatus -> Assessment -> Assessment
withStatus s (Assessment key c r refs a d p _) = Assessment key c r refs a d p s
