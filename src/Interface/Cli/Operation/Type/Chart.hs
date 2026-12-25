-- | 勘定科目と補助科目の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Chart (ChartOperation (..)) where

import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountRequest (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountRequest (..))
import Application.Port.Chart.MoveAccount (MoveAccountRequest (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountRequest (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountRequest (..))
import Application.Port.Chart.RenameAccount (RenameAccountRequest (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementRequest (..))


data ChartOperation
    = AddAccountOp AddAccountRequest
    | RenameAccountOp RenameAccountRequest
    | MoveAccountOp MoveAccountRequest
    | DeactivateAccountOp DeactivateAccountRequest
    | ReactivateAccountOp ReactivateAccountRequest
    | AddSubaccountOp AddSubaccountRequest
    | ChangeSubaccountOp ChangeSubaccountRequest
    | DeactivateSubaccountOp DeactivateSubaccountRequest
    | ReactivateSubaccountOp ReactivateSubaccountRequest
    | SetSubaccountRequirementOp SetSubaccountRequirementRequest
    deriving stock (Eq, Show)
