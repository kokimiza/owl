-- | 勘定科目と補助科目の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Chart (chartWrite) where

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Chart.ChangeSubaccount (changeSubaccount)
import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Command.Chart.DeactivateSubaccount (deactivateSubaccount)
import Application.Command.Chart.MoveAccount (moveAccount)
import Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Application.Command.Chart.RenameAccount (renameAccount)
import Application.Command.Chart.SetSubaccountRequirement (setSubaccountRequirement)
import Application.Port.Chart.AddAccount (AddAccountResponse (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountResponse (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountResponse (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountResponse (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountResponse (..))
import Application.Port.Chart.MoveAccount (MoveAccountResponse (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountResponse (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountResponse (..))
import Application.Port.Chart.RenameAccount (RenameAccountResponse (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Chart
import Interface.Controller.Book.Operate.Write


chartWrite :: ChartOperation -> Write
chartWrite = \case
    AddAccountOp r -> Write (with addAccount r) AccountAdded (pure . responseAccountCode) none
    RenameAccountOp r -> Write (with renameAccount r) AccountRenamed (pure . responseRenamedCode) none
    MoveAccountOp r -> Write (with moveAccount r) AccountMoved (pure . responseMovedCode) none
    DeactivateAccountOp r ->
        Write (with deactivateAccount r) AccountDeactivated (\(DeactivateAccountResponse c) -> [c]) none
    ReactivateAccountOp r ->
        Write (with reactivateAccount r) AccountReactivated (\(ReactivateAccountResponse c) -> [c]) none
    AddSubaccountOp r -> Write (with addSubaccount r) SubaccountAdded (pure . responseSubaccountCode) none
    ChangeSubaccountOp r -> Write (with changeSubaccount r) SubaccountChanged (pure . responseChangedCode) none
    DeactivateSubaccountOp r ->
        Write
            (with deactivateSubaccount r)
            SubaccountDeactivated
            (\(DeactivateSubaccountResponse c) -> [c])
            none
    ReactivateSubaccountOp r ->
        Write
            (with reactivateSubaccount r)
            SubaccountReactivated
            (\(ReactivateSubaccountResponse c) -> [c])
            none
    SetSubaccountRequirementOp r ->
        Write
            (with setSubaccountRequirement r)
            SubaccountRequirementSet
            (pure . responseRequirementAccount)
            none
