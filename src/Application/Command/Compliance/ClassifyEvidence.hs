-- | 証憑の法令上の保存区分の記録（@owl compliance classify@、設計書 6.20.2、FR-PRS-001）。
module Application.Command.Compliance.ClassifyEvidence
    ( classifyEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.ClassifyEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)

import Domain.Preservation qualified as P


classifyEvidence
    :: CommandEnv
    -> BookState
    -> ClassifyEvidenceRequest
    -> Either AppError (Committed ClassifyEvidenceResponse)
classifyEvidence env state request = do
    (evidence, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEvidence (bookEvidence state) (ceEvidence request))
                <*> resolved (resolveReason "理由" (ceReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WritePreservation (P.ClassifyEvidence evidence (Just (ceProfile request, reason))) :| [])
    pure $ respond committed \after -> ClassifyEvidenceResponse (displayEvidenceIn (bookEvidence after) evidence)
