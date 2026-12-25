-- | 会計期間・締め・方針・帳簿の設定の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Period (PeriodOperation (..)) where

import Application.Port.Book.ChangeBookSetting (ChangeBookSettingRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Closing.CloseYear (CloseYearRequest (..))
import Application.Port.Closing.ReopenClose (ReopenCloseRequest (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionRequest (..))


data PeriodOperation
    = ClosePeriodOp ClosePeriodRequest
    | CloseYearOp CloseYearRequest
    | ReopenCloseOp ReopenCloseRequest
    | AddFiscalYearOp AddFiscalYearRequest
    | AdoptPolicyVersionOp AdoptPolicyVersionRequest
    | ChangeBookSettingOp ChangeBookSettingRequest
    deriving stock (Eq, Show)
