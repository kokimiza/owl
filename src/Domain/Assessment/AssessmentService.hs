-- | 評価の提案・確定・置き換えの判断（設計書 6.17.4）。
module Domain.Assessment.AssessmentService
    ( AssessmentContext (..)
    , propose
    , receive
    , validateSupersession
    , validateConclusion
    , confirm
    , supersede
    , requireStatus
    , validateTargets
    )
where

import Control.Monad (unless, void, when)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Maybe (isNothing)
import Data.Time.Calendar (Day)

import Domain.Assessment.Entity
import Domain.Assessment.Error
import Domain.Assessment.State
import Domain.Fact (knownOn)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)
import Domain.Shared.Validation (toEither)


data AssessmentContext = AssessmentContext {periodFor :: EntityRef -> Maybe AffectedPeriod, policyOn :: Day -> Maybe PolicyRef}


-- | 評価を提案する。対象の期間と、その日に適用される方針を写し取る。
propose
    :: AssessmentContext
    -> AssessmentId
    -> AssessmentInput
    -> AssessmentState
    -> Either [AssessmentError] Assessment
propose ctx i (AssessmentInput input why standards actor date) state = do
    unless (isNothing (findAssessment i state)) (Left [DuplicateAssessment i])
    content <- case input of
        ErrorInput refs timing existed obtainable reasonable conclusion -> do
            known <- first (map KnowledgeError) (toEither (knownOn timing))
            periods <-
                nubOrd . toList
                    <$> traverse (\ref -> maybe (Left [InvalidSubject ref]) Right (periodFor ctx ref)) refs
            validateConclusion existed conclusion periods
            pure (ErrorContent refs known existed obtainable reasonable conclusion periods)
        MaterialityInput targets others amounts factors conclusion -> do
            validateTargets (toList targets <> others) state
            pure (MaterialityContent targets others amounts factors conclusion)
    pure (Assessment i content why standards actor date (policyOn ctx date) Proposed)


{- | 受け取った提案を、書いた人が見た期間と方針の版で確かめ直す。

@seenPeriods@ は、対象ごとの、書いた人が見たはずの期間（事実は訂正の前の日付のものも含む）。
@isApplicable@ は、その版が採用済みで、その日までに適用が始まっているか。
並行した締め・報告・方針の採用は、提案を断る理由にしない。方針の版は、確定するときに今の版と比べる。
-}
receive
    :: (EntityRef -> [AffectedPeriod])
    -> (PolicyRef -> Day -> Bool)
    -> Assessment
    -> AssessmentState
    -> Either [AssessmentError] AssessmentEvent
receive seenPeriods isApplicable recorded state = do
    unless (isNothing (findAssessment i state)) (Left [DuplicateAssessment i])
    unless (assessmentStatus recorded == Proposed) (Left [WrongAssessmentStatus i])
    unless
        (maybe True (`isApplicable` assessmentDay recorded) (assessmentPolicy recorded))
        (Left [UnknownPolicy i])
    case assessmentContent recorded of
        ErrorContent refs _ existed _ _ conclusion periods -> do
            let
                seen = map (\ref -> (ref, seenPeriods ref)) (toList refs)
                unmatched = [ref | (ref, candidates) <- seen, not (any (`elem` periods) candidates)]
                invented = any (`notElem` concatMap snd seen) periods
            unless (null unmatched) (Left (map InvalidSubject unmatched))
            when (invented || nubOrd periods /= periods) (Left [PeriodsDisagree i])
            validateConclusion existed conclusion periods
        MaterialityContent targets others _ _ _ -> validateTargets (toList targets <> others) state
    pure (AssessmentProposed recorded)
    where
        i = assessmentId recorded


{- | 結論が事実と合うか。当時なかった情報は誤謬にならず、過年度の誤謬は承認された報告を含むときだけ、
当期の誤謬は含まないときだけ選べる。
-}
validateConclusion :: Answer -> ErrorConclusion -> [AffectedPeriod] -> Either [AssessmentError] ()
validateConclusion existed conclusion periods = unless (null errors) (Left errors)
    where
        reported = any (any ((>= Approved) . snd) . reportedIn) periods
        errors =
            [InformationDidNotExist | No _ <- [existed], conclusion /= NotAnError]
                <> [ ConflictsWithReportStage
                   | (conclusion == PriorPeriodError && not reported) || (conclusion == CurrentPeriodError && reported)
                   ]


-- | 評価を確定する。重要性の判断は、対象の誤謬の評価が確定したままであることを確かめ直す。
confirm
    :: AssessmentContext -> AssessmentId -> AssessmentState -> Either [AssessmentError] [AssessmentEvent]
confirm ctx i state = do
    assessment <- requireStatus i Proposed state
    case assessmentContent assessment of
        MaterialityContent targets others _ _ _ -> validateTargets (toList targets <> others) state
        ErrorContent {} -> pure ()
    pure [confirmed ctx assessment]


-- | 確定した評価を、新しい評価に置き換える。元の評価は理由とともに残る。
supersede
    :: AssessmentContext
    -> AssessmentId
    -> AssessmentId
    -> AssessmentInput
    -> Reason
    -> AssessmentState
    -> Either [AssessmentError] [AssessmentEvent]
supersede ctx old new input why state = do
    _ <- requireStatus old Confirmed state
    fresh <- propose ctx new input state
    pure [AssessmentProposed fresh, confirmed ctx fresh, AssessmentSuperseded old new why]


confirmed :: AssessmentContext -> Assessment -> AssessmentEvent
confirmed ctx assessment = AssessmentConfirmed (assessmentId assessment) (policyOn ctx (assessmentDay assessment))


-- | 確定した二つの評価の一方を、もう一方で置き換えられるか。
validateSupersession
    :: AssessmentId -> AssessmentId -> AssessmentState -> Either [AssessmentError] ()
validateSupersession old new state = requireStatus old Confirmed state *> void (requireStatus new Confirmed state)


requireStatus
    :: AssessmentId -> AssessmentStatus -> AssessmentState -> Either [AssessmentError] Assessment
requireStatus i status state = case findAssessment i state of
    Nothing -> Left [UnknownAssessment i]
    Just a
        | assessmentStatus a == status -> Right a
        | otherwise -> Left [WrongAssessmentStatus i]


-- | 重要性の判断の対象は、確定した誤謬の評価に限る。
validateTargets :: [AssessmentId] -> AssessmentState -> Either [AssessmentError] ()
validateTargets ids state = unless (null invalid) (Left invalid)
    where
        invalid = [InvalidErrorAssessment i | i <- nubOrd ids, not (isConfirmedError state i)]
