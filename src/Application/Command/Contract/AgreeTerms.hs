-- | 返済の条件の登録（FR-SCH-001）。利息の約束を写すときも、写した値をこの契約の条件として記録する（DEC-045）。
module Application.Command.Contract.AgreeTerms
    ( agreeTerms
    )
where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.TermsInput
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Book (BookCommand (..), BookError (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..), copyInterestConvention)
import Domain.Contract.Schedule


agreeTerms
    :: CommandEnv -> BookState -> AgreeTermsRequest -> Either AppError (Committed AgreeTermsResponse)
agreeTerms env state request = do
    (contract, principal', repayment') <-
        requested
            ( (,,)
                <$> resolved (resolveContract contracts (atContract request))
                <*> resolved (resolveAmount (tiPrincipal input))
                <*> resolveRepayment (tiRepayment input)
            )
    convention <- case tiConvention input of
        StatedConvention stated -> Right stated
        CopiedConvention shown -> do
            source <- requested (resolved (resolveContract contracts shown))
            first (Rejected . pure . BookContractError) (copyInterestConvention source contract contracts)
    let
        terms =
            FinancingTerms {
                side = tiSide input
                , opening = (if tiCarriedIn input then CarriedIn else AtInception) (tiOpeningOn input) principal'
                , rates = (tiOpeningOn input, tiRate input) :| []
                , repayment = repayment'
                , dueDates = tiDueDates input
                , interest = convention
                }
    committed <- commitCommands env state (WriteContract (AgreeTerms contract terms) :| [])
    pure (respond committed (\s -> AgreeTermsResponse (displayContractIn (bookContracts s) contract)))
    where
        input = atTerms request
        contracts = bookContracts state
