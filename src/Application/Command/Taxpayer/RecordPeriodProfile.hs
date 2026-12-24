-- | 課税期間の属性の記録（FR-TXP-002）。重なり・規則の組・会計年度の検証はドメインが行う（TP1・TP5）。
module Application.Command.Taxpayer.RecordPeriodProfile
    ( recordPeriodProfile
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Input (resolveProfile)
import Application.Port.Taxpayer.RecordPeriodProfile
import Domain.Book (BookCommand (..), BookState)
import Domain.Taxpayer (TaxpayerCommand (..), profilePeriod, taxPeriodText)


recordPeriodProfile
    :: CommandEnv
    -> BookState
    -> RecordPeriodProfileRequest
    -> Either AppError (Committed PeriodProfileResponse)
recordPeriodProfile env state request = do
    profile <- requested (resolveProfile (rppProfile request))
    committed <- commitCommands env state (WriteTaxpayer (RecordPeriodProfile profile) :| [])
    pure (respond committed (const (PeriodProfileResponse (taxPeriodText (profilePeriod profile)))))
