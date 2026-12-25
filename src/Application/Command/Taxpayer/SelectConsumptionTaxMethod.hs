-- | 課税期間の消費税の計算方式の選択（FR-TXP-003）。方式の評価は規則によりドメインが行う（TP4）。
module Application.Command.Taxpayer.SelectConsumptionTaxMethod
    ( selectConsumptionTaxMethod
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Application.Port.Resolve.Reference (resolveEvidence)
import Application.Port.Resolve.Value (resolveAnswers)
import Application.Port.Taxpayer.SelectConsumptionTaxMethod
import Domain.Book (BookCommand (..), BookState, bookEvidence, bookTaxpayer)
import Domain.Taxpayer
    ( MethodSelection (..)
    , TaxPeriodMethod (..)
    , TaxpayerCommand (..)
    , findTaxpayer
    , methodHistory
    , mkTaxPeriodId
    , taxPeriodText
    )


selectConsumptionTaxMethod
    :: CommandEnv
    -> BookState
    -> SelectConsumptionTaxMethodRequest
    -> Either AppError (Committed SelectConsumptionTaxMethodResponse)
selectConsumptionTaxMethod env state request = do
    (period, election, answers) <-
        requested
            ( (,,)
                <$> resolved
                    (maybe (Left [MalformedReference (smPeriod request)]) Right (mkTaxPeriodId (smPeriod request)))
                <*> traverse (resolved . resolveEvidence (bookEvidence state)) (smElection request)
                <*> resolved (resolveAnswers (smAnswers request))
            )
    let
        selection =
            MethodSelection {
                selectedMethod = smMethod request
                , selectionAnswers = answers
                , selectionAppliedOn = smAppliedOn request
                , selectionElection = election
                }
    committed <-
        commitCommands env state (WriteTaxpayer (SelectConsumptionTaxMethod period selection) :| [])
    pure $
        respond committed $ \after ->
            SelectConsumptionTaxMethodResponse (taxPeriodText period) $
                case reverse (foldMap (methodHistory period) (findTaxpayer (bookTaxpayer after))) of
                    latest : _ -> Just (methodEligibility latest)
                    [] -> Nothing
