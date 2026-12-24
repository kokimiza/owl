-- | 課税期間の属性の訂正（FR-TXP-002）。前の記録は残し、理由を持つ新しい記録にする（TP2）。
module Application.Command.Taxpayer.CorrectPeriodProfile
    ( correctPeriodProfile
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveProfile)
import Application.Port.Resolve.Value (resolveReason)
import Application.Port.Taxpayer.CorrectPeriodProfile
import Domain.Book (BookCommand (..), BookState)
import Domain.Taxpayer (TaxpayerCommand (..), profilePeriod, taxPeriodText)


correctPeriodProfile
    :: CommandEnv
    -> BookState
    -> CorrectPeriodProfileRequest
    -> Either AppError (Committed PeriodProfileResponse)
correctPeriodProfile env state request = do
    (profile, reason) <-
        requested
            ( (,)
                <$> resolveProfile (cppProfile request)
                <*> resolved (resolveReason "reason" (cppReason request))
            )
    committed <- commitCommands env state (WriteTaxpayer (CorrectPeriodProfile profile reason) :| [])
    pure (respond committed (const (PeriodProfileResponse (taxPeriodText (profilePeriod profile)))))
