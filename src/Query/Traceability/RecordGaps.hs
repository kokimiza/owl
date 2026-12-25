-- | 記録ごとの不足
module Query.Traceability.RecordGaps
    ( currentGaps
    , originGaps
    , decisionGaps
    , subjectEvidenceGaps
    , evidenceFileGaps
    )
where

import Data.Foldable (toList)
import Data.Maybe (isJust, listToMaybe)

import Domain.Book (BookState, bookEvidence, bookStorage)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability.Gap
import Query.Traceability.Node

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Ledger.Journal qualified as Journal
import Domain.Storage qualified as Storage


{- | 要約の不足のうち、そのノードの記録のほかの部分（証憑・保存先）から分かるもの。射影の記録には使わず、
最後の状態の要約にだけ足す（証憑や保存先が変わるたびに、ノードを作り直さない）。
-}
currentGaps :: BookState -> NodeRef -> [Gap]
currentGaps state = \case
    EntityNode (RefEvidence i) | isJust (Evidence.findEvidence i (bookEvidence state)) -> evidenceFileGaps state i
    EntityNode subject@(RefFact _) -> subjectEvidenceGaps state subject
    EntityNode subject@(RefDecision _) -> subjectEvidenceGaps state subject
    _ -> []


-- | 判断の記録がない仕訳の不足。予定から作った仕訳は、もとの予定を示す。
originGaps :: Journal.Origin -> [Gap]
originGaps = \case
    Journal.FromDecisions _ -> []
    Journal.CorrectionOf _ _ _ -> []
    Journal.AdjustmentOf _ _ -> []
    Journal.FromRecurrence occurrence -> [RecurrenceWithoutDecision occurrence]
    Journal.FromSchedule contract _ -> [ScheduleWithoutDecision contract]
    -- 根拠は、取り崩す元の仕訳から辿れる
    Journal.ScheduledReversalOf _ -> []
    _ -> [NoDecision]


decisionGaps :: Decision.AccountingDecision -> [Gap]
decisionGaps decision =
    [NoFact | null subjects || all (not . isFact) subjects]
        <> [NoPolicy | not (isJust (Decision.decisionPolicy decision))]
        <> [ NoCalculation
           | Decision.inputKind (Decision.decisionInput decision)
                `elem` [Decision.Measurement, Decision.Estimate]
           , not (isJust (Decision.inputCalculation (Decision.decisionInput decision)))
           ]
    where
        subjects = toList (Decision.inputSubjects (Decision.decisionInput decision))
        isFact = \case
            RefFact _ -> True
            _ -> False


{- | 対象の証憑の状態を不足として示す。証憑がある場合は不足にしない
（原本の確認状態は証憑ノード側の 'evidenceFileGaps' で示す）。
-}
subjectEvidenceGaps :: BookState -> EntityRef -> [Gap]
subjectEvidenceGaps state subject =
    case Evidence.deriveSubjectEvidenceStatus subject (bookEvidence state) of
        Evidence.Evidenced _ -> []
        Evidence.Waived kind reason -> [EvidenceWaived kind reason]
        Evidence.NoEvidence -> [EvidenceMissing]
        Evidence.EvidenceNotApplicable -> []


{- | 原本の確認状態。検証の記録から判断し、確認していないことを
確認済みのように見せない。所在がなければ未確認とする。
-}
evidenceFileGaps :: BookState -> Evidence.EvidenceId -> [Gap]
evidenceFileGaps state evidenceId =
    let
        locations = Storage.findActiveLocationsOf evidenceId (bookStorage state)
        verifications = concatMap Storage.locationVerifications locations
        hashResults =
            [ Storage.verificationResult v
            | v <- verifications
            , Storage.verificationKind v == Storage.ContentHashVerified
            ]
        latestAvailability =
            listToMaybe
                [ Storage.observedAvailability o
                | l <- locations
                , Just o <- [Storage.currentObservation l]
                ]
    in
        if any isHashMismatch hashResults
            then [EvidenceFileAltered]
            else
                if any isObjectNotFound hashResults || latestAvailability == Just Storage.Missing
                    then [EvidenceFileMissing]
                    else
                        if Storage.Passed `elem` hashResults
                            then []
                            else [EvidenceNotChecked]
    where
        isHashMismatch = \case
            Storage.Failed Storage.HashMismatch -> True
            _ -> False
        isObjectNotFound = \case
            Storage.Failed Storage.ObjectNotFound -> True
            _ -> False
