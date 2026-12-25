-- | 返済の条件の変更（FR-SCH-005）。適用開始日より前の回は変わらない。
module Application.Command.Contract.AmendTerms
    ( amendTerms
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.AmendTerms
import Application.Port.Contract.TermsInput (resolveChange)
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


amendTerms
    :: CommandEnv -> BookState -> AmendTermsRequest -> Either AppError (Committed AmendTermsResponse)
amendTerms env state request = do
    (contract, changed, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveContract (bookContracts state) (amtContract request))
                <*> resolveChange (amtChange request)
                <*> resolved (resolveReason "reason" (amtReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (AmendTerms contract (amtEffectiveOn request) changed reason) :| [])
    pure (respond committed (\s -> AmendTermsResponse (displayContractIn (bookContracts s) contract)))
