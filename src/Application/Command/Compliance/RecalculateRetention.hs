-- | 保存期間の計算し直し（@owl compliance recalculate@、設計書 6.20.6、FR-RET-003）。課税期間の現在の属性と規則の組で計算し、前の計算は残す。
module Application.Command.Compliance.RecalculateRetention
    ( recalculateRetention
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.RecalculateRetention
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayObligationIn, resolveObligation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookPreservation)

import Domain.Preservation qualified as P


recalculateRetention
    :: CommandEnv
    -> BookState
    -> RecalculateRetentionRequest
    -> Either AppError (Committed RecalculateRetentionResponse)
recalculateRetention env state request = do
    (obligation, reason) <-
        requested
            ( (,)
                <$> resolved (resolveObligation (bookPreservation state) (rrObligation request))
                <*> resolved (resolveReason "理由" (rrReason request))
            )
    committed <-
        commitCommands env state (WritePreservation (P.RecalculateRetention obligation reason) :| [])
    pure $ respond committed \after ->
        RecalculateRetentionResponse
            (displayObligationIn (bookPreservation after) obligation)
            (shown <$> P.findObligation obligation (bookPreservation after))
    where
        shown o = (o, P.retentionStatus (envToday env) (P.recordedResult (P.latestRetention o)))
