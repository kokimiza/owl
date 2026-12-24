-- | 納税者の登録（FR-TXP-001）。管轄は日本だけ。
module Application.Command.Taxpayer.RegisterTaxpayer
    ( registerTaxpayer
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Taxpayer.RegisterTaxpayer
import Domain.Book (BookCommand (..), BookState)
import Domain.Shared.Id (displayId)
import Domain.Taxpayer (Jurisdiction (..), TaxpayerCommand (..), TaxpayerInput (..))


registerTaxpayer
    :: CommandEnv
    -> BookState
    -> RegisterTaxpayerRequest
    -> Either AppError (Committed RegisterTaxpayerResponse)
registerTaxpayer env state request = do
    committed <-
        commitCommands
            env
            state
            ( WriteTaxpayer
                (RegisterTaxpayer taxpayer (TaxpayerInput (rtxLegalName request) (rtxBusinessName request) JP))
                :| []
            )
    pure (respond committed (const (RegisterTaxpayerResponse (displayId taxpayer))))
    where
        taxpayer = freshId 1 env
