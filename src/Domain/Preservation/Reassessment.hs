-- | 法定保存の再評価の対象と、照合の新しさの基準（設計書 6.20.5）。
module Domain.Preservation.Reassessment
    ( verificationFreshness
    , evidenceToReassess
    , latestAssessment
    )
where

import Data.Maybe (listToMaybe)
import Data.Time.Clock (NominalDiffTime, nominalDay)

import Domain.Evidence
import Domain.Preservation


-- | 原本の照合を新しいとみなす長さ。過ぎたものは、照合し直すまで要確認になる（FR-STG-003）。
verificationFreshness :: NominalDiffTime
verificationFreshness = 365 * nominalDay


latestAssessment :: EvidenceId -> PreservationState -> Maybe ComplianceAssessment
latestAssessment e = listToMaybe . findAssessmentsOf e


-- | 電子取引データとして保存する有効な証憑のうち、まだ「要件を満たす」と評価できていないもの。
evidenceToReassess :: EvidenceState -> PreservationState -> [EvidenceId]
evidenceToReassess evidence preservation =
    [ evidenceId e
    | e <- findAllEvidence evidence
    , evidenceStatus e == Current
    , profileOf e == ElectronicTransactionPreservation
    , fmap complianceResult (latestAssessment (evidenceId e) preservation) /= Just Compliant
    ]
    where
        -- 分類の記録がなければ、取得の方法から求める
        profileOf e =
            maybe
                (classify (acquisitionMethod (artifactAcquisition (originalArtifact e))))
                classifiedProfile
                (findClassification (evidenceId e) preservation)
