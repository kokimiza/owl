{- | 法定保存の評価の作り直し（@owl compliance reassess@、設計書 6.19.4・6.20、FR-PRS-005・FR-RUL-004）。

現在の記録と課税期間に採用した規則で評価し、新しい判定として記録する。前の判定は書き換えず、置き換えの関係を残す。
一件も対象がなければ記録しない。
-}
module Application.Command.Compliance.ReassessCompliance
    ( reassessCompliance
    )
where

import Data.Bifunctor (first)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (NominalDiffTime, nominalDay)

import Data.List.NonEmpty qualified as NE

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.ReassessCompliance
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book (BookCommand (..), BookState, bookEvidence, bookPreservation)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P


reassessCompliance
    :: CommandEnv
    -> BookState
    -> ReassessComplianceRequest
    -> Either AppError (Committed ReassessComplianceResponse)
reassessCompliance env state (ReassessComplianceRequest wanted) = do
    one <- traverse (first InvalidRequest . resolveEvidence (bookEvidence state)) wanted
    targets <- maybe (Left NothingToRecord) Right (nonEmpty (maybe unsettled pure one))
    committed <- commitCommands env state (NE.zipWith assess (NE.iterate (+ 1) 1) targets)
    pure $
        respond committed $ \after ->
            ReassessComplianceResponse
                [ (displayEvidenceIn (bookEvidence after) e, P.complianceResult a)
                | e <- NE.toList targets
                , Just a <- [latest e (bookPreservation after)]
                ]
    where
        assess i e =
            WritePreservation $
                P.AssessCompliance
                    (freshId i env)
                    e
                    (envRecordedAt env)
                    verificationFreshness
                    (P.complianceId <$> latest e (bookPreservation state))
        latest e = listToMaybe . P.findAssessmentsOf e
        unsettled =
            [ i
            | e <- E.findAllEvidence (bookEvidence state)
            , E.evidenceStatus e == E.Current
            , let
                i = E.evidenceId e
                method = E.acquisitionMethod (E.artifactAcquisition (E.originalArtifact e))
            , maybe (P.classify method) P.classifiedProfile (P.findClassification i (bookPreservation state))
                == P.ElectronicTransactionPreservation
            , (P.complianceResult <$> latest i (bookPreservation state)) /= Just P.Compliant
            ]


-- | 原本の照合を新しいとみなす長さ。過ぎたものは、照合し直すまで要確認になる（FR-STG-003）。
verificationFreshness :: NominalDiffTime
verificationFreshness = 365 * nominalDay
