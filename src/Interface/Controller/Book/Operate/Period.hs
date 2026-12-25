-- | 会計期間・締め・方針・帳簿の設定の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Period (periodWrite) where

import Application.Command.Book.ChangeBookSetting (changeBookSetting)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.CloseYear (closeYear)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Port.Book.ChangeBookSetting (ChangeBookSettingResponse (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodResponse (..))
import Application.Port.Closing.CloseYear (CloseYearResponse (..))
import Application.Port.Closing.ReopenClose (ReopenCloseResponse (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearResponse (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Period
import Interface.Controller.Book.Operate.Write


periodWrite :: PeriodOperation -> Write
periodWrite = \case
    ClosePeriodOp r ->
        Write (with closePeriod r) Closed (\x -> responseClose x : responseCloseReports x) none
    CloseYearOp r ->
        Write (with closeYear r) YearClosed (\x -> responseYearClose x : responseYearCloseReports x) none
    ReopenCloseOp r -> Write (with reopenClose r) Reopened (pure . responseReopenedClose) none
    AddFiscalYearOp r -> Write (with addFiscalYear r) YearAdded (pure . responseFiscalYear) none
    AdoptPolicyVersionOp r -> Write (with adoptPolicyVersion r) PolicyAdopted (pure . responsePolicyVersion) none
    ChangeBookSettingOp r -> Write (with changeBookSetting r) BookSettingChanged (pure . responseBookName) none
