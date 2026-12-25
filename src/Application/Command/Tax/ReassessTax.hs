-- | 税務判定の再評価（FR-TAX-014、設計書 6.16.4）。新しい判定を記録し、元の判定は理由とともに残す。
module Application.Command.Tax.ReassessTax
    ( reassessTax
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Application.Port.Resolve.Reference (displayTaxAssessmentIn, resolveTaxAssessment)
import Application.Port.Resolve.Value (resolveReason)
import Application.Port.Tax.AssessTax (resolveTaxContent)
import Application.Port.Tax.ReassessTax
import Domain.Book (BookCommand (..), BookState, bookTax)

import Domain.Tax qualified as Tax


reassessTax
    :: CommandEnv -> BookState -> ReassessTaxRequest -> Either AppError (Committed ReassessTaxResponse)
reassessTax env state request = do
    (content, earlier, why) <-
        requested
            ( (,,)
                <$> resolveTaxContent state (rtContent request)
                <*> resolved previous
                <*> resolved (resolveReason "理由" (rtReason request))
            )
    let
        assessment = freshId 1 env
        kept = Tax.taxAssessmentInput earlier
    committed <-
        commitCommands
            env
            state
            ( WriteTax
                ( Tax.ReassessTax
                    assessment
                    (Tax.taxAssessmentId earlier)
                    (content (Tax.taxSubject kept) (Tax.taxPeriod kept))
                    (envRecordedAt env)
                    why
                )
                :| []
            )
    pure $ respond committed \after ->
        ReassessTaxResponse
            (displayTaxAssessmentIn (bookTax after) assessment)
            (displayTaxAssessmentIn (bookTax after) (Tax.taxAssessmentId earlier))
    where
        previous = do
            i <- resolveTaxAssessment (bookTax state) (rtPrevious request)
            maybe (Left [UnknownReference (rtPrevious request)]) Right (Tax.findTaxAssessment i (bookTax state))
