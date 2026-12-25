-- | 勘定科目ごとの軸の要否（FR-MGT-001、MG2）。これから確定する仕訳に効く。
module Application.Command.Chart.RequireAxis (requireAxis) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.RequireAxis
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveAxis)
import Application.Port.Resolve.Reference (resolveAccountAny)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (SetAxisRequirement), code, findAccount)


requireAxis
    :: CommandEnv
    -> BookState
    -> RequireAxisRequest
    -> Either AppError (Committed RequireAxisResponse)
requireAxis env state request = do
    (account, axis, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveAccountAny state (rxAccount request))
                <*> resolved (resolveAxis state (rxAxis request))
                <*> resolved (resolveReason "reason" (rxReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteAccount (SetAxisRequirement account axis (rxRequirement request) reason) :| [])
    pure
        (respond committed (\s -> RequireAxisResponse (foldMap code (findAccount account (bookChart s)))))
