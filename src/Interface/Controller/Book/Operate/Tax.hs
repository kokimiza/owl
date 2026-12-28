-- | 納税者と税務判定の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Tax (taxWrite) where

import Application.Command.Tax.AssessTax (assessTax)
import Application.Command.Tax.ConfirmLineTax (confirmLineTax)
import Application.Command.Tax.ReassessTax (reassessTax)
import Application.Command.Tax.RecordTaxReturn (recordTaxReturn)
import Application.Command.Tax.WithdrawTaxReturn (withdrawTaxReturn)
import Application.Command.Taxpayer.CorrectPeriodProfile (correctPeriodProfile)
import Application.Command.Taxpayer.RecordPeriodProfile (recordPeriodProfile)
import Application.Command.Taxpayer.RegisterTaxpayer (registerTaxpayer)
import Application.Command.Taxpayer.SelectConsumptionTaxMethod (selectConsumptionTaxMethod)
import Application.Port.Resolve.Input (PeriodProfileResponse (..))
import Application.Port.Tax.AssessTax (AssessTaxResponse (..))
import Application.Port.Tax.ConfirmLineTax (ConfirmLineTaxResponse (..))
import Application.Port.Tax.ReassessTax (ReassessTaxResponse (..))
import Application.Port.Tax.RecordTaxReturn (RecordTaxReturnResponse (..))
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnResponse (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerResponse (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod
    ( SelectConsumptionTaxMethodResponse (..)
    )
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Catalog.Language (Language)
import Interface.Cli.Operation.Type.Tax
import Interface.Controller.Book.Operate.Write
import Interface.Presenter.Tax.Assessment (presentTaxOutcome)
import Interface.Presenter.Taxpayer.Method (presentEligibility)


taxWrite :: Language -> TaxOperation -> Write
taxWrite lang = \case
    RegisterTaxpayerOp r -> Write (with registerTaxpayer r) TaxpayerRegistered (pure . responseTaxpayer) none
    RecordPeriodProfileOp r -> Write (with recordPeriodProfile r) ProfileRecorded (pure . responsePeriod) none
    CorrectPeriodProfileOp r -> Write (with correctPeriodProfile r) ProfileCorrected (pure . responsePeriod) none
    SelectConsumptionTaxMethodOp r ->
        Write
            (with selectConsumptionTaxMethod r)
            MethodSelected
            (pure . responseMethodPeriod)
            (\state response -> presentEligibility lang state (responseEligibility response))
    ConfirmLineTaxOp r -> Write (with confirmLineTax r) LineTaxConfirmed (pure . responseTaxLine) none
    RecordTaxReturnOp r -> Write (with recordTaxReturn r) ReturnRecorded (pure . responseTaxReturn) none
    WithdrawTaxReturnOp r -> Write (with withdrawTaxReturn r) ReturnRecordWithdrawn (pure . responseWithdrawnReturn) none
    AssessTaxOp r ->
        Write
            (with assessTax r)
            TaxAssessed
            (pure . responseTaxAssessment)
            (\state x -> presentTaxOutcome lang state (responseTaxAssessment x))
    ReassessTaxOp r ->
        Write
            (with reassessTax r)
            TaxReassessed
            (\x -> [responseTaxReassessment x, responseReplacedTaxAssessment x])
            (\state x -> presentTaxOutcome lang state (responseTaxReassessment x))
