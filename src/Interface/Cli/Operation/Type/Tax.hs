-- | 納税者と税務判定の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Tax (TaxOperation (..)) where

import Application.Port.Tax.AssessTax (AssessTaxRequest (..))
import Application.Port.Tax.ConfirmLineTax (ConfirmLineTaxRequest (..))
import Application.Port.Tax.ReassessTax (ReassessTaxRequest (..))
import Application.Port.Tax.RecordTaxReturn (RecordTaxReturnRequest (..))
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnRequest (..))
import Application.Port.Taxpayer.CorrectPeriodProfile (CorrectPeriodProfileRequest (..))
import Application.Port.Taxpayer.RecordPeriodProfile (RecordPeriodProfileRequest (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerRequest (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod (SelectConsumptionTaxMethodRequest (..))


data TaxOperation
    = RegisterTaxpayerOp RegisterTaxpayerRequest
    | RecordPeriodProfileOp RecordPeriodProfileRequest
    | CorrectPeriodProfileOp CorrectPeriodProfileRequest
    | SelectConsumptionTaxMethodOp SelectConsumptionTaxMethodRequest
    | AssessTaxOp AssessTaxRequest
    | ReassessTaxOp ReassessTaxRequest
    | ConfirmLineTaxOp ConfirmLineTaxRequest
    | RecordTaxReturnOp RecordTaxReturnRequest
    | WithdrawTaxReturnOp WithdrawTaxReturnRequest
    deriving stock (Eq, Show)
