-- | 実施した保存措置の記録（@owl compliance measure@、設計書 6.20.3、FR-PRS-003・FR-ETX-002）。
module Application.Command.Compliance.RecordPreservation
    ( recordPreservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.RecordPreservation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence, resolveObligation)
import Domain.Book (BookCommand (..), BookState, bookEvidence, bookPreservation)

import Domain.Preservation qualified as P


recordPreservation
    :: CommandEnv
    -> BookState
    -> RecordPreservationRequest
    -> Either AppError (Committed RecordPreservationResponse)
recordPreservation env state request = do
    (evidence, obligation, measure) <-
        requested
            ( (,,)
                <$> resolved (evidenceOf (rpEvidence request))
                <*> traverse (resolved . resolveObligation (bookPreservation state)) (rpObligation request)
                <*> case rpMeasure request of
                    Applied m -> pure m
                    ByRegulation regulation -> P.ProcessingRegulation <$> resolved (evidenceOf regulation)
            )
    committed <-
        commitCommands
            env
            state
            ( WritePreservation
                ( P.RecordPreservation
                    P.PreservationRecord {
                        P.recordId = freshId 1 env
                        , P.recordEvidence = evidence
                        , P.recordObligation = obligation
                        , P.recordMeasure = P.TamperPrevention measure
                        , P.recordPerformedAt = envRecordedAt env
                        , P.recordPerformedBy = recordedBy env
                        , P.recordDetail = rpDetail request
                        , P.recordLocation = Nothing
                        }
                )
                :| []
            )
    pure $ respond committed \after -> RecordPreservationResponse (displayEvidenceIn (bookEvidence after) evidence)
    where
        evidenceOf = resolveEvidence (bookEvidence state)
