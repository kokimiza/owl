-- | 前払・前受の期間配分の登録（FR-SCH-008）。記録するのは条件だけで、配分した額は保存しない。
module Application.Command.Contract.ApportionAmount
    ( apportionAmount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.ApportionAmount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveAmount, resolveDateRange)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..), findContract, nextApportionmentNumber)
import Domain.Contract.Apportionment (ApportionmentTerms (..))


apportionAmount
    :: CommandEnv
    -> BookState
    -> ApportionAmountRequest
    -> Either AppError (Committed ApportionAmountResponse)
apportionAmount env state request = do
    (contract, amount, period) <-
        requested
            ( (,,)
                <$> resolved (resolveContract contracts (aaContract request))
                <*> resolved (resolveAmount (aaTotal request))
                <*> resolved (resolveDateRange (aaFrom request) (aaTo request))
            )
    let
        terms =
            ApportionmentTerms {
                apportionmentSide = aaSide request
                , apportionedTotal = amount
                , servicePeriod = period
                , apportionmentBasis = aaBasis request
                , apportionmentRounding = aaRounding request
                }
    committed <- commitCommands env state (WriteContract (ApportionAmount contract terms) :| [])
    pure . respond committed $ \s ->
        ApportionAmountResponse
            (displayContractIn (bookContracts s) contract)
            (maybe 1 nextApportionmentNumber (findContract contract contracts))
    where
        contracts = bookContracts state
