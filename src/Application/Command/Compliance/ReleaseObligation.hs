-- | 期限を過ぎた保存義務の終了の記録（@owl compliance release@、設計書 6.20.6、FR-RET-004）。期限はドメインが評価し直し、続いていれば拒否する。
module Application.Command.Compliance.ReleaseObligation
    ( releaseObligation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.ReleaseObligation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayObligationIn, resolveObligation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookPreservation)

import Domain.Preservation qualified as P


releaseObligation
    :: CommandEnv
    -> BookState
    -> ReleaseObligationRequest
    -> Either AppError (Committed ReleaseObligationResponse)
releaseObligation env state request = do
    (obligation, reason) <-
        requested
            ( (,)
                <$> resolved (resolveObligation (bookPreservation state) (roObligation request))
                <*> resolved (resolveReason "理由" (roReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WritePreservation (P.ReleaseObligation obligation reason (envToday env)) :| [])
    pure $ respond committed \after ->
        ReleaseObligationResponse (displayObligationIn (bookPreservation after) obligation)
