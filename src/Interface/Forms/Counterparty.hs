-- | 取引先の入力欄の画面（FR-MST-008）。
module Interface.Forms.Counterparty
    ( registerCounterpartyForm
    , changeCounterpartyForm
    , deactivateCounterpartyForm
    , reactivateCounterpartyForm
    )
where

import Interface.Catalog.Master.ChangeCounterparty
    ( changeCounterpartyFieldLabel
    , changeCounterpartyTitle
    )
import Interface.Catalog.Master.DeactivateCounterparty
    ( deactivateCounterpartyFieldLabel
    , deactivateCounterpartyTitle
    )
import Interface.Catalog.Master.ReactivateCounterparty
    ( reactivateCounterpartyFieldLabel
    , reactivateCounterpartyTitle
    )
import Interface.Catalog.Master.RegisterCounterparty
    ( registerCounterpartyFieldLabel
    , registerCounterpartyTitle
    )
import Interface.Controller.Master.ChangeCounterparty
    ( ChangeCounterpartyField (..)
    , changeCounterpartyUseCase
    )
import Interface.Controller.Master.DeactivateCounterparty
    ( DeactivateCounterpartyField (..)
    , deactivateCounterpartyUseCase
    )
import Interface.Controller.Master.ReactivateCounterparty
    ( ReactivateCounterpartyField (..)
    , reactivateCounterpartyUseCase
    )
import Interface.Controller.Master.RegisterCounterparty
    ( RegisterCounterpartyField (..)
    , registerCounterpartyUseCase
    )
import Interface.Forms.Definition
import Interface.Presenter.Master.ChangeCounterparty (presentChangeCounterparty)
import Interface.Presenter.Master.DeactivateCounterparty (presentDeactivateCounterparty)
import Interface.Presenter.Master.ReactivateCounterparty (presentReactivateCounterparty)
import Interface.Presenter.Master.RegisterCounterparty (presentRegisterCounterparty)


registerCounterpartyForm :: FormDefinition RegisterCounterpartyField
registerCounterpartyForm =
    masterDefinition
        registerCounterpartyTitle
        registerCounterpartyFieldLabel
        presentRegisterCounterparty
        registerCounterpartyUseCase


changeCounterpartyForm :: FormDefinition ChangeCounterpartyField
changeCounterpartyForm =
    masterDefinition
        changeCounterpartyTitle
        changeCounterpartyFieldLabel
        presentChangeCounterparty
        changeCounterpartyUseCase


deactivateCounterpartyForm :: FormDefinition DeactivateCounterpartyField
deactivateCounterpartyForm =
    masterDefinition
        deactivateCounterpartyTitle
        deactivateCounterpartyFieldLabel
        presentDeactivateCounterparty
        deactivateCounterpartyUseCase


reactivateCounterpartyForm :: FormDefinition ReactivateCounterpartyField
reactivateCounterpartyForm =
    masterDefinition
        reactivateCounterpartyTitle
        reactivateCounterpartyFieldLabel
        presentReactivateCounterparty
        reactivateCounterpartyUseCase
