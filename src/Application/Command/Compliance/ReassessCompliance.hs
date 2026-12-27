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

import Data.List.NonEmpty qualified as NE

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.ReassessCompliance
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookEvidence
    , bookPreservation
    , preservationContext
    )

import Domain.Preservation qualified as P
import Domain.Preservation.Reassessment qualified as P


reassessCompliance
    :: CommandEnv
    -> BookState
    -> ReassessComplianceRequest
    -> Either AppError (Committed ReassessComplianceResponse)
reassessCompliance env state (ReassessComplianceRequest wanted) = do
    one <- traverse (first InvalidRequest . resolveEvidence (bookEvidence state)) wanted
    targets <-
        maybe
            (Left NothingToRecord)
            Right
            ( nonEmpty
                ( maybe
                    ( P.evidenceToReassess
                        (preservationContext state)
                        (envRecordedAt env)
                        (bookEvidence state)
                        (bookPreservation state)
                    )
                    pure
                    one
                )
            )
    committed <- commitCommands env state (NE.zipWith assess (NE.iterate (+ 1) 1) targets)
    pure $
        respond committed $ \after ->
            ReassessComplianceResponse
                [ (displayEvidenceIn (bookEvidence after) e, P.complianceResult a)
                | e <- NE.toList targets
                , Just a <- [P.latestAssessment e (bookPreservation after)]
                ]
    where
        assess i e =
            WritePreservation $
                P.AssessCompliance
                    (freshId i env)
                    e
                    (envRecordedAt env)
                    P.verificationFreshness
                    (P.complianceId <$> P.latestAssessment e (bookPreservation state))
