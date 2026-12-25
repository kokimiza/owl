-- | 税務判定の記録（FR-TAX-001〜004・014、設計書 6.16.1）。仕訳は作らない。
module Application.Command.Tax.AssessTax
    ( assessTax
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Application.Port.Resolve.Reference (displayTaxAssessmentIn, resolveSubject)
import Application.Port.Tax.AssessTax
import Domain.Book (BookCommand (..), BookState, bookTax)
import Domain.Taxpayer (mkTaxPeriodId)

import Domain.Tax qualified as Tax


assessTax
    :: CommandEnv -> BookState -> AssessTaxRequest -> Either AppError (Committed AssessTaxResponse)
assessTax env state request = do
    input <-
        requested
            ( (\content subject period -> content subject period)
                <$> resolveTaxContent state (atContent request)
                <*> resolved (resolveSubject state (atSubject request))
                <*> resolved
                    (maybe (Left [MalformedReference (atPeriod request)]) Right (mkTaxPeriodId (atPeriod request)))
            )
    let
        assessment = freshId 1 env
    committed <-
        commitCommands env state (WriteTax (Tax.AssessTax assessment input (envRecordedAt env)) :| [])
    pure $ respond committed \after -> AssessTaxResponse (displayTaxAssessmentIn (bookTax after) assessment)
