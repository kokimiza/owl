-- | 契約書の証憑の紐付け（FR-CTR-004）。契約と証憑の両方が帳簿にあることを確かめる。
module Application.Command.Contract.LinkContractEvidence
    ( linkContractEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.LinkContractEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts, bookEvidence)
import Domain.Contract (ContractCommand (..))


linkContractEvidence
    :: CommandEnv
    -> BookState
    -> LinkContractEvidenceRequest
    -> Either AppError (Committed LinkContractEvidenceResponse)
linkContractEvidence env state request = do
    (contract, evidence, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveContract (bookContracts state) (lceContract request))
                <*> resolved (resolveEvidence (bookEvidence state) (lceEvidence request))
                <*> resolved (resolveReason "reason" (lceReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (LinkContractEvidence contract evidence reason) :| [])
    pure
        ( respond
            committed
            (\s -> LinkContractEvidenceResponse (displayContractIn (bookContracts s) contract))
        )
