-- | 提出した申告を記録する（FR-AMD-001・002・004）。申告書そのものは作らず、提出もしない。
module Application.Command.Tax.RecordTaxReturn (recordTaxReturn) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (MalformedReference), resolved)
import Application.Port.Resolve.Reference (displayTaxReturnIn, resolveReport, resolveTaxReturn)
import Application.Port.Tax.RecordTaxReturn
import Domain.Book (BookCommand (..), BookState, bookReports, bookTaxReturns)
import Domain.TaxReturn
import Domain.Taxpayer (mkTaxPeriodId)


recordTaxReturn
    :: CommandEnv
    -> BookState
    -> RecordTaxReturnRequest
    -> Either AppError (Committed RecordTaxReturnResponse)
recordTaxReturn env state request = do
    input <-
        requested
            ( ( \period report original ->
                    TaxReturnInput {
                        returnKind = maybe InitialReturn kindOf (rrAmends request)
                        , returnTax = rrTax request
                        , returnPeriod = period
                        , returnFiledOn = rrFiledOn request
                        , returnReport = report
                        , returnAmends = original
                        , returnReason = amReason <$> rrAmends request
                        , returnDifferences = []
                        }
              )
                <$> resolved
                    (maybe (Left [MalformedReference (rrPeriod request)]) Right (mkTaxPeriodId (rrPeriod request)))
                <*> traverse (resolved . resolveReport (bookReports state)) (rrReport request)
                <*> traverse (resolved . resolveTaxReturn (bookTaxReturns state) . amOriginal) (rrAmends request)
            )
    committed <- commitCommands env state (WriteTaxReturn (RecordTaxReturn new input) :| [])
    pure (respond committed (\s -> RecordTaxReturnResponse (displayTaxReturnIn (bookTaxReturns s) new)))
    where
        new = freshId 1 env
        kindOf amends = if amByAuthority amends then CorrectionByAuthority else AmendedReturn
