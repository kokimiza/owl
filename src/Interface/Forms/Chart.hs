-- | 勘定科目と補助科目の入力欄の画面（FR-MST-008）。
module Interface.Forms.Chart
    ( addAccountForm
    , renameAccountForm
    , moveAccountForm
    , deactivateAccountForm
    , reactivateAccountForm
    , setSubaccountRequirementForm
    , addSubaccountForm
    , changeSubaccountForm
    , deactivateSubaccountForm
    , reactivateSubaccountForm
    )
where

import Interface.Catalog.Chart.AddAccount (addAccountFieldLabel, addAccountTitle)
import Interface.Catalog.Chart.AddSubaccount (addSubaccountFieldLabel, addSubaccountTitle)
import Interface.Catalog.Chart.ChangeSubaccount
    ( changeSubaccountFieldLabel
    , changeSubaccountTitle
    )
import Interface.Catalog.Chart.DeactivateAccount
    ( deactivateAccountFieldLabel
    , deactivateAccountTitle
    )
import Interface.Catalog.Chart.DeactivateSubaccount
    ( deactivateSubaccountFieldLabel
    , deactivateSubaccountTitle
    )
import Interface.Catalog.Chart.MoveAccount (moveAccountFieldLabel, moveAccountTitle)
import Interface.Catalog.Chart.ReactivateAccount
    ( reactivateAccountFieldLabel
    , reactivateAccountTitle
    )
import Interface.Catalog.Chart.ReactivateSubaccount
    ( reactivateSubaccountFieldLabel
    , reactivateSubaccountTitle
    )
import Interface.Catalog.Chart.RenameAccount (renameAccountFieldLabel, renameAccountTitle)
import Interface.Catalog.Chart.SetSubaccountRequirement
    ( setSubaccountRequirementFieldLabel
    , setSubaccountRequirementTitle
    )
import Interface.Controller.Chart.AddAccount (AddAccountField (..), addAccountUseCase)
import Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..), addSubaccountUseCase)
import Interface.Controller.Chart.ChangeSubaccount
    ( ChangeSubaccountField (..)
    , changeSubaccountUseCase
    )
import Interface.Controller.Chart.DeactivateAccount
    ( DeactivateAccountField (..)
    , deactivateAccountUseCase
    )
import Interface.Controller.Chart.DeactivateSubaccount
    ( DeactivateSubaccountField (..)
    , deactivateSubaccountUseCase
    )
import Interface.Controller.Chart.MoveAccount (MoveAccountField (..), moveAccountUseCase)
import Interface.Controller.Chart.ReactivateAccount
    ( ReactivateAccountField (..)
    , reactivateAccountUseCase
    )
import Interface.Controller.Chart.ReactivateSubaccount
    ( ReactivateSubaccountField (..)
    , reactivateSubaccountUseCase
    )
import Interface.Controller.Chart.RenameAccount (RenameAccountField (..), renameAccountUseCase)
import Interface.Controller.Chart.SetSubaccountRequirement
    ( SetSubaccountRequirementField (..)
    , setSubaccountRequirementUseCase
    )
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Forms.Definition
import Interface.Presenter.Chart.AddAccount (presentAddAccount)
import Interface.Presenter.Chart.AddSubaccount (presentAddSubaccount)
import Interface.Presenter.Chart.ChangeSubaccount (presentChangeSubaccount)
import Interface.Presenter.Chart.DeactivateAccount (presentDeactivateAccount)
import Interface.Presenter.Chart.DeactivateSubaccount (presentDeactivateSubaccount)
import Interface.Presenter.Chart.MoveAccount (presentMoveAccount)
import Interface.Presenter.Chart.ReactivateAccount (presentReactivateAccount)
import Interface.Presenter.Chart.ReactivateSubaccount (presentReactivateSubaccount)
import Interface.Presenter.Chart.RenameAccount (presentRenameAccount)
import Interface.Presenter.Chart.SetSubaccountRequirement (presentSetSubaccountRequirement)


addAccountForm :: FormDefinition AddAccountField
addAccountForm =
    (masterDefinition addAccountTitle addAccountFieldLabel presentAddAccount addAccountUseCase) {
        definedLookup = \case
            AddAccountParent -> Just SummaryAccounts
            _ -> Nothing
        }


renameAccountForm :: FormDefinition RenameAccountField
renameAccountForm =
    masterDefinition
        renameAccountTitle
        renameAccountFieldLabel
        presentRenameAccount
        renameAccountUseCase


moveAccountForm :: FormDefinition MoveAccountField
moveAccountForm =
    (masterDefinition moveAccountTitle moveAccountFieldLabel presentMoveAccount moveAccountUseCase) {
        definedLookup = \case
            MoveAccountNewParent -> Just SummaryAccounts
            _ -> Nothing
        }


deactivateAccountForm :: FormDefinition DeactivateAccountField
deactivateAccountForm =
    masterDefinition
        deactivateAccountTitle
        deactivateAccountFieldLabel
        presentDeactivateAccount
        deactivateAccountUseCase


reactivateAccountForm :: FormDefinition ReactivateAccountField
reactivateAccountForm =
    masterDefinition
        reactivateAccountTitle
        reactivateAccountFieldLabel
        presentReactivateAccount
        reactivateAccountUseCase


setSubaccountRequirementForm :: FormDefinition SetSubaccountRequirementField
setSubaccountRequirementForm =
    masterDefinition
        setSubaccountRequirementTitle
        setSubaccountRequirementFieldLabel
        presentSetSubaccountRequirement
        setSubaccountRequirementUseCase


addSubaccountForm :: FormDefinition AddSubaccountField
addSubaccountForm =
    ( masterDefinition
        addSubaccountTitle
        addSubaccountFieldLabel
        presentAddSubaccount
        addSubaccountUseCase
    ) {
        definedLookup = \case
            AddSubaccountAccount -> Just PostableAccounts
            _ -> Nothing
        }


changeSubaccountForm :: FormDefinition ChangeSubaccountField
changeSubaccountForm =
    masterDefinition
        changeSubaccountTitle
        changeSubaccountFieldLabel
        presentChangeSubaccount
        changeSubaccountUseCase


deactivateSubaccountForm :: FormDefinition DeactivateSubaccountField
deactivateSubaccountForm =
    masterDefinition
        deactivateSubaccountTitle
        deactivateSubaccountFieldLabel
        presentDeactivateSubaccount
        deactivateSubaccountUseCase


reactivateSubaccountForm :: FormDefinition ReactivateSubaccountField
reactivateSubaccountForm =
    masterDefinition
        reactivateSubaccountTitle
        reactivateSubaccountFieldLabel
        presentReactivateSubaccount
        reactivateSubaccountUseCase
