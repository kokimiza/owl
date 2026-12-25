-- | 拠点の入力欄の画面（FR-MST-008）。
module Interface.Forms.Office
    ( registerOfficeForm
    , changeOfficeForm
    , setPrimaryOfficeForm
    , closeOfficeForm
    )
where

import Interface.Catalog.Master.ChangeOffice (changeOfficeFieldLabel, changeOfficeTitle)
import Interface.Catalog.Master.CloseOffice (closeOfficeFieldLabel, closeOfficeTitle)
import Interface.Catalog.Master.RegisterOffice (registerOfficeFieldLabel, registerOfficeTitle)
import Interface.Catalog.Master.SetPrimaryOffice
    ( setPrimaryOfficeFieldLabel
    , setPrimaryOfficeTitle
    )
import Interface.Controller.Master.ChangeOffice (ChangeOfficeField (..), changeOfficeUseCase)
import Interface.Controller.Master.CloseOffice (CloseOfficeField (..), closeOfficeUseCase)
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Controller.Master.RegisterOffice (RegisterOfficeField (..), registerOfficeUseCase)
import Interface.Controller.Master.SetPrimaryOffice
    ( SetPrimaryOfficeField (..)
    , setPrimaryOfficeUseCase
    )
import Interface.Forms.Definition
import Interface.Presenter.Master.ChangeOffice (presentChangeOffice)
import Interface.Presenter.Master.CloseOffice (presentCloseOffice)
import Interface.Presenter.Master.RegisterOffice (presentRegisterOffice)
import Interface.Presenter.Master.SetPrimaryOffice (presentSetPrimaryOffice)


registerOfficeForm :: FormDefinition RegisterOfficeField
registerOfficeForm =
    masterDefinition
        registerOfficeTitle
        registerOfficeFieldLabel
        presentRegisterOffice
        registerOfficeUseCase


changeOfficeForm :: FormDefinition ChangeOfficeField
changeOfficeForm =
    masterDefinition changeOfficeTitle changeOfficeFieldLabel presentChangeOffice changeOfficeUseCase


setPrimaryOfficeForm :: FormDefinition SetPrimaryOfficeField
setPrimaryOfficeForm =
    masterDefinition
        setPrimaryOfficeTitle
        setPrimaryOfficeFieldLabel
        presentSetPrimaryOffice
        setPrimaryOfficeUseCase


closeOfficeForm :: FormDefinition CloseOfficeField
closeOfficeForm =
    (masterDefinition closeOfficeTitle closeOfficeFieldLabel presentCloseOffice closeOfficeUseCase) {
        definedLookup = \case
            CloseOfficeSuccessor -> Just Offices
            _ -> Nothing
        }
