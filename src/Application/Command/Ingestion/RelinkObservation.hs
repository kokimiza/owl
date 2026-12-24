{- | 観測情報の対応付けの訂正（設計書 11.2 の @owl amend OBS@）。

対応付けの解除と新しい対応付けを一つの Tx にまとめる。どちらかが拒否されれば何も変えない。
元の対応付けと訂正の理由は履歴に残る。
-}
module Application.Command.Ingestion.RelinkObservation
    ( relinkObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Ingestion.RelinkObservation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayObservationIn
    , resolveFact
    , resolveObservation
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookFacts, bookIngestion)
import Domain.Ingestion (IngestionCommand (..))


relinkObservation
    :: CommandEnv
    -> BookState
    -> RelinkObservationRequest
    -> Either AppError (Committed RelinkObservationResponse)
relinkObservation env state request = do
    (observation, fact, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveObservation (bookIngestion state) (rloObservation request))
                <*> resolved (resolveFact (bookFacts state) (rloFact request))
                <*> resolved (resolveReason "reason" (rloReason request))
            )
    committed <-
        commitCommands env state $
            WriteIngestion (UnresolveObservation observation reason)
                :| [WriteIngestion (IdentifyObservation observation fact (recordedBy env) reason)]
    pure
        ( respond
            committed
            (RelinkObservationResponse . flip displayObservationIn observation . bookIngestion)
        )
