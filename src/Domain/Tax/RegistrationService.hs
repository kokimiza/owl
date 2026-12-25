-- | 仕入先の登録の確認の記録。
module Domain.Tax.RegistrationService
    ( checkRegistration
    )
where

import Data.Maybe (isJust)

import Data.Text qualified as T

import Domain.Master.Counterparty (mkInvoiceRegistrationNumber)
import Domain.Shared.Validation (check, toEither)
import Domain.Tax.Context
import Domain.Tax.Registration (RegistrationCheck (..), RegistrationStatus (..))
import Domain.Tax.State


-- | 登録の確認を記録する。番号の形式の正否は申告を信用せず、ここで計算し直す。
checkRegistration :: TaxContext -> RegistrationCheck -> TaxState -> Either [TaxError] TaxEvent
checkRegistration context checkRecord state =
    RegistrationChecked
        checkRecord {checkFormatValid = isJust (mkInvoiceRegistrationNumber (checkNumber checkRecord))}
        <$ toEither
            ( check
                (counterpartyExists context (checkCounterparty checkRecord))
                (CounterpartyNotFound (checkCounterparty checkRecord))
                *> check (not (T.null (T.strip (checkSource checkRecord)))) BlankRegistrationSource
                *> check (validPeriod (checkStatus checkRecord)) InvalidRegistrationPeriod
                *> check
                    (all ((/= checkId checkRecord) . checkId) (allRegistrationChecks state))
                    (DuplicateRegistrationCheckId (checkId checkRecord))
            )
    where
        validPeriod = \case
            RegistrationActive from (Just lastDay) -> from <= lastDay
            _ -> True
