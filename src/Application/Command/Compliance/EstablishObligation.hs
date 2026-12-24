-- | 証憑の保存義務の記録と保存期間の計算（@owl compliance oblige@、設計書 6.20.1・6.20.6、FR-RET-001）。期間は課税期間に採用した規則でドメインが計算する。
module Application.Command.Compliance.EstablishObligation
    ( establishObligation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.EstablishObligation
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Application.Port.Resolve.Reference (displayObligationIn, resolveEvidence)
import Domain.Book (BookCommand (..), BookState, bookEvidence, bookPreservation)
import Domain.Taxpayer (mkTaxPeriodId)

import Domain.Preservation qualified as P


establishObligation
    :: CommandEnv
    -> BookState
    -> EstablishObligationRequest
    -> Either AppError (Committed EstablishObligationResponse)
establishObligation env state request = do
    (evidence, period) <-
        requested
            ( (,)
                <$> resolved (resolveEvidence (bookEvidence state) (eoEvidence request))
                <*> resolved
                    (maybe (Left [MalformedReference (eoPeriod request)]) Right (mkTaxPeriodId (eoPeriod request)))
            )
    let
        obligation = freshId 1 env
    committed <-
        commitCommands
            env
            state
            (WritePreservation (P.EstablishObligation obligation evidence period (eoInput request)) :| [])
    pure $ respond committed \after ->
        EstablishObligationResponse
            (displayObligationIn (bookPreservation after) obligation)
            (shown <$> P.findObligation obligation (bookPreservation after))
    where
        shown o = (o, P.retentionStatus (envToday env) (P.recordedResult (P.latestRetention o)))
