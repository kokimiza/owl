-- | 後から確かめた、明細の消費税の項目を記録する（FR-JNL-015）。仕訳は変えず、前の値と理由を残す。
module Application.Command.Tax.ConfirmLineTax (confirmLineTax) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (UnknownReference), lineTaxProblem, resolved)
import Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Application.Port.Resolve.Value (resolveReason, resolveRegistrationNumber)
import Application.Port.Tax.ConfirmLineTax
import Domain.Book (BookCommand (..), BookState, bookLedger, bookLegalRules, bookManagement)
import Domain.Ledger.JournalEntry (accountingDate, findEntry, findLine, lineAmount)
import Domain.Management (ManagementCommand (ReassignLineTags), effectiveTags)
import Domain.Management.Tags (LineTags (..), PartyRegistration (..))
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor, toMoney)
import Domain.Tax.LineRateService (LineTaxRevision (..), reviseLineTax)


confirmLineTax
    :: CommandEnv
    -> BookState
    -> ConfirmLineTaxRequest
    -> Either AppError (Committed ConfirmLineTaxResponse)
confirmLineTax env state request = do
    (LineId i number, registration, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveLine ledger (clLine request))
                <*> traverse registrationOf (clRegistration request)
                <*> resolved (resolveReason "reason" (clReason request))
            )
    tags <- requested . resolved $ do
        entry <- known (findEntry i ledger)
        line <- known (findLine number entry)
        let
            current = effectiveTags (bookManagement state) entry line
        tax <-
            first (pure . lineTaxProblem) $
                reviseLineTax
                    (bookLegalRules state)
                    (accountingDate entry)
                    (envToday env)
                    (minor (toMoney (lineAmount line)))
                    (tagTax current)
                    LineTaxRevision {
                        revisedTreatment = clTreatment request
                        , revisedRate = clRate request
                        , revisedInclusive = clInclusive request
                        , revisedTaxAmount = clTaxAmount request
                        , revisedRegistration = registration
                        }
        pure current {tagTax = Just tax}
    committed <-
        commitCommands env state (WriteManagement (ReassignLineTags i number tags reason) :| [])
    pure
        (respond committed (\s -> ConfirmLineTaxResponse (displayLineIn (bookLedger s) (LineId i number))))
    where
        ledger = bookLedger state
        registrationOf = \case
            NumberRequest number Nothing -> RegistrationWritten <$> resolveRegistrationNumber number
            NumberRequest number (Just on) -> (`RegistrationConfirmed` on) <$> resolveRegistrationNumber number
            NotRegisteredRequest on -> pure (RegistrationAbsent on)
        known :: Maybe a -> Either [RequestError] a
        known = maybe (Left (pure (UnknownReference (clLine request)))) Right
