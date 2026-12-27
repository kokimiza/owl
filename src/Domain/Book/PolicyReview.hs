{- | 後から採用した方針の適用期間に残る、前の方針で行った確定済みの判断（設計書 6.6）。
判断も評価も、自動では直さない。見直すかどうかは利用者が決める。
-}
module Domain.Book.PolicyReview
    ( judgementsUnderReplacedPolicy
    )
where

import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Domain.Shared.Ref (EntityRef (..))

import Domain.Assessment qualified as Assessment
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


{- | この日までの確定した判断と評価のうち、今その日に適用される方針の版が、従った版と違うもの。
転記の有無は問わない。仕訳を作ると決めた判断は、下書きか有効な転記が残っているときだけ数える
（破棄や取消で、判断の結果がもう帳簿に効いていないため）。
-}
judgementsUnderReplacedPolicy
    :: Day
    -> Policy.PolicyState
    -> Journal.LedgerState
    -> Decision.DecisionState
    -> Assessment.AssessmentState
    -> [EntityRef]
judgementsUnderReplacedPolicy through policies ledger decisions assessments =
    [ RefDecision (Decision.decisionId decision)
    | decision <- Decision.allDecisions decisions
    , Decision.decisionStatus decision == Decision.Confirmed
    , isReplaced
        (Decision.inputEffectiveOn (Decision.decisionInput decision))
        (Decision.decisionPolicy decision)
    , isInForce decision
    ]
        <> [ RefAssessment (Assessment.assessmentId assessment)
           | assessment <- Assessment.allAssessments assessments
           , Assessment.assessmentStatus assessment == Assessment.Confirmed
           , isReplaced (Assessment.assessmentDay assessment) (Assessment.assessmentPolicy assessment)
           ]
    where
        isReplaced day followed =
            day <= through && followed /= (Policy.versionRef <$> Policy.applicablePolicy day policies)
        isInForce decision = case Decision.decisionOutcome decision of
            Decision.NoPosting _ -> True
            Decision.Postings _ _ -> Decision.decisionId decision `Set.member` withEntry
        withEntry =
            Set.fromList
                ( concatMap
                    (Journal.originDecisions . Journal.origin)
                    (Journal.findDraftEntries ledger <> Journal.findActiveEntries ledger)
                )
