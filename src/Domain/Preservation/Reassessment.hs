-- | 法定保存の再評価の対象と、成り立たなくなった評価（設計書 6.20.4）。
module Domain.Preservation.Reassessment
    ( verificationFreshness
    , evidenceToReassess
    , latestAssessment
    , isSettledResult
    , lapsedAssessment
    , lapsedAssessments
    )
where

import Data.Maybe (isJust, listToMaybe)
import Data.Time.Clock (UTCTime (..))

import Domain.Evidence
import Domain.Preservation
import Domain.Preservation.AssessmentService (verificationFreshness)


latestAssessment :: EvidenceId -> PreservationState -> Maybe ComplianceAssessment
latestAssessment e = listToMaybe . findAssessmentsOf e


-- | 対応の要らない結果（適合か対象外）か。
isSettledResult :: ComplianceResult -> Bool
isSettledResult = not . isUnresolvedResult


{- | 適合か対象外と評価したことがあるのに、今の前提で計算すると、どちらでもない証憑の、今の評価。

評価は、その時点の前提での計算を写したもので、後から書き換えない。最新の評価ではなく、これまでの評価を見る。評価し直しても、
要件を満たすまで残る。保存義務をすべて解除した証憑は、保存を終えたものなので除く。ただし、解除した後の訂正で期限が延び、
計算し直すと続いている義務があれば、まだ終わっていない。
-}
lapsedAssessment
    :: PreservationContext -> UTCTime -> PreservationState -> EvidenceId -> Maybe Evaluation
lapsedAssessment context at state e
    | not
        (latest == Just NotJudged || any (isSettledResult . complianceResult) (findAssessmentsOf e state)) =
        Nothing
    | not (null obligations) && not (any isActiveObligation obligations) && null running = Nothing
    | otherwise = case evaluateCompliance context at verificationFreshness e state of
        Right current | noLongerHolds (evaluatedResult current) -> Just current
        _ -> Nothing
    where
        latest = complianceResult <$> latestAssessment e state
        -- 事業の規則では判定しないと記録したものは、判定するようになったときに評価し直す
        noLongerHolds result
            | latest == Just NotJudged = result /= NotJudged
            | otherwise = not (isSettledResult result)
        obligations = findObligationsOf e state
        running = runningObligations context (utctDay at) e state


-- | 有効な証憑のうち、評価が成り立たなくなったもの。
lapsedAssessments
    :: PreservationContext -> UTCTime -> EvidenceState -> PreservationState -> [EvidenceId]
lapsedAssessments context at evidence state =
    [ evidenceId e
    | e <- findAllEvidence evidence
    , evidenceStatus e == Current
    , isJust (lapsedAssessment context at state (evidenceId e))
    ]


{- | 電子取引データとして保存する有効な証憑のうち、「要件を満たす」と評価できていないか、その評価が成り立たなくなったもの。

事業の規則では判定しないと記録したものは、評価し直しても変わらないので含めない。
-}
evidenceToReassess
    :: PreservationContext -> UTCTime -> EvidenceState -> PreservationState -> [EvidenceId]
evidenceToReassess context at evidence state =
    [ evidenceId e
    | e <- findAllEvidence evidence
    , evidenceStatus e == Current
    , profileOf e == ElectronicTransactionPreservation
    , (complianceResult <$> latestAssessment (evidenceId e) state)
        `notElem` [Just Compliant, Just NotJudged]
        || isJust (lapsedAssessment context at state (evidenceId e))
    ]
    where
        -- 分類の記録がなければ、取得の方法から求める
        profileOf e =
            maybe
                (classify (acquisitionMethod (artifactAcquisition (originalArtifact e))))
                classifiedProfile
                (findClassification (evidenceId e) state)
