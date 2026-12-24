-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）。理由を必須とする。
module Application.Command.Evidence.WaiveEvidence
    ( waiveEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.WaiveEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayWaiverIn, resolveLegalRule, resolveSubject)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)

import Domain.Evidence qualified as Evidence


waiveEvidence
    :: CommandEnv -> BookState -> WaiveEvidenceRequest -> Either AppError (Committed WaiveEvidenceResponse)
waiveEvidence env state request = do
    (subject, kind, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveSubject state (weSubject request))
                <*> resolved (waiverKind (weKind request))
                <*> resolved (resolveReason "reason" (weReason request))
            )
    let
        waiver = freshId 1 env
    committed <-
        commitCommands
            env
            state
            (WriteEvidence (Evidence.WaiveEvidence waiver subject kind reason) :| [])
    pure (respond committed (WaiveEvidenceResponse . flip displayWaiverIn waiver . bookEvidence))
    where
        waiverKind = \case
            Plain kind -> Right kind
            ByLegalException rule -> Evidence.LegalExceptionApplied <$> resolveLegalRule state rule
