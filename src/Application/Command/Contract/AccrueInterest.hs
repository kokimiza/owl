-- | 指定した日までの利息の見越し（後払い）・繰延べ（先払い）の下書きを作る（設計書 6.34.4）。確定はしない。
module Application.Command.Contract.AccrueInterest
    ( accrueInterest
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.AccrueInterest
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, displayEntryIn, resolveContract)
import Application.Port.Resolve.Value (resolveAccount)
import Domain.Book (BookCommand (..), BookState, bookChart, bookContracts, bookLedger)
import Domain.Contract (contractContent, contractTitle, findContract)
import Domain.Contract.SettlementService (InterestCandidate (..))


accrueInterest
    :: CommandEnv
    -> BookState
    -> AccrueInterestRequest
    -> Either AppError (Committed AccrueInterestResponse)
accrueInterest env state request = do
    (contract, interest, balance) <-
        requested
            ( (,,)
                <$> resolved (resolveContract contracts (aiContract request))
                <*> account (aiInterestAccount request)
                <*> account (aiBalanceAccount request)
            )
    let
        entry = freshId 1 env
        title = foldMap (contractTitle . contractContent) (findContract contract contracts)
        candidate =
            InterestCandidate {
                interestContract = contract
                , interestThrough = aiThrough request
                , interestAccount = interest
                , interestBalanceAccount = balance
                , interestReverseOn = aiReverseOn request
                , interestDescription = fromMaybe title (aiDescription request)
                }
    committed <- commitCommands env state (DraftScheduleInterest entry candidate :| [])
    pure . respond committed $ \s ->
        AccrueInterestResponse
            (displayContractIn (bookContracts s) contract)
            (displayEntryIn (bookLedger s) entry)
    where
        contracts = bookContracts state
        account = resolved . resolveAccount (bookChart state)
