-- | 契約書の証憑の紐付けの解除（FR-CTR-004）。経緯はイベントに残る。
module Application.Command.Contract.UnlinkContractEvidence
    ( unlinkContractEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.UnlinkContractEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts, bookEvidence)
import Domain.Contract (ContractCommand (..))


unlinkContractEvidence
    :: CommandEnv
    -> BookState
    -> UnlinkContractEvidenceRequest
    -> Either AppError (Committed UnlinkContractEvidenceResponse)
unlinkContractEvidence env state request = do
    (contract, evidence, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveContract (bookContracts state) (uceContract request))
                <*> resolved (resolveEvidence (bookEvidence state) (uceEvidence request))
                <*> resolved (resolveReason "reason" (uceReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (UnlinkContractEvidence contract evidence reason) :| [])
    pure
        ( respond
            committed
            (\s -> UnlinkContractEvidenceResponse (displayContractIn (bookContracts s) contract))
        )
