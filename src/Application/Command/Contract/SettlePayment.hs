-- | 予定の回から、元本と利息を分けた下書きと対応付けを一つの Tx で作る（FR-SCH-007、PS5）。確定はしない。
module Application.Command.Contract.SettlePayment
    ( settlePayment
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.SettlePayment
import Application.Port.Contract.SettlementInput (resolveBasis)
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, displayEntryIn, resolveContract)
import Application.Port.Resolve.Value (resolveAccount, resolveAmount)
import Domain.Book (BookCommand (..), BookState, bookChart, bookContracts, bookLedger)
import Domain.Contract (contractContent, contractTitle, findContract)
import Domain.Contract.SettlementService (PaymentCandidate (..), SplitInput (..))


settlePayment
    :: CommandEnv -> BookState -> SettlePaymentRequest -> Either AppError (Committed SettlePaymentResponse)
settlePayment env state request = do
    (contract, money, accounts, split) <-
        requested
            ( (,,,)
                <$> resolved (resolveContract contracts (spContract request))
                <*> account (spMoneyAccount request)
                <*> traverse (traverse account) (spAccounts request)
                <*> splitOf (spAmount request)
            )
    let
        entry = freshId 1 env
        title = foldMap (contractTitle . contractContent) (findContract contract contracts)
        candidate =
            PaymentCandidate {
                paymentContract = contract
                , paymentLine = spPayment request
                , paymentOn = spPaidOn request
                , paymentMoney = money
                , paymentAccounts = Map.fromList accounts
                , paymentSplit = split
                , paymentDescription = fromMaybe title (spDescription request)
                }
    committed <- commitCommands env state (DraftSchedulePayment entry candidate :| [])
    pure . respond committed $ \s ->
        SettlePaymentResponse
            (displayContractIn (bookContracts s) contract)
            (displayEntryIn (bookLedger s) entry)
    where
        contracts = bookContracts state
        account = resolved . resolveAccount (bookChart state)
        splitOf = \case
            AllOwed -> pure InFull
            PartOwed amount -> InStatutoryOrder <$> resolved (resolveAmount amount)
            Itemized parts basis ->
                Stated <$> traverse (traverse (resolved . resolveAmount)) parts <*> resolved (resolveBasis basis)
