-- | 仕訳の型の入力欄の画面（FR-MST-008）。
module Interface.Forms.Template
    ( registerJournalTemplateForm
    , changeJournalTemplateForm
    , deactivateJournalTemplateForm
    , reactivateJournalTemplateForm
    , applyJournalTemplateForm
    )
where

import Interface.Catalog.Master.ApplyJournalTemplate
    ( applyJournalTemplateFieldLabel
    , applyJournalTemplateTitle
    )
import Interface.Catalog.Master.ChangeJournalTemplate
    ( changeJournalTemplateFieldLabel
    , changeJournalTemplateTitle
    )
import Interface.Catalog.Master.DeactivateJournalTemplate
    ( deactivateJournalTemplateFieldLabel
    , deactivateJournalTemplateTitle
    )
import Interface.Catalog.Master.ReactivateJournalTemplate
    ( reactivateJournalTemplateFieldLabel
    , reactivateJournalTemplateTitle
    )
import Interface.Catalog.Master.RegisterJournalTemplate
    ( registerJournalTemplateFieldLabel
    , registerJournalTemplateTitle
    )
import Interface.Controller.Master.ApplyJournalTemplate
    ( ApplyJournalTemplateField (..)
    , applyJournalTemplateUseCase
    )
import Interface.Controller.Master.ChangeJournalTemplate
    ( ChangeJournalTemplateField (..)
    , changeJournalTemplateUseCase
    )
import Interface.Controller.Master.DeactivateJournalTemplate
    ( DeactivateJournalTemplateField (..)
    , deactivateJournalTemplateUseCase
    )
import Interface.Controller.Master.ReactivateJournalTemplate
    ( ReactivateJournalTemplateField (..)
    , reactivateJournalTemplateUseCase
    )
import Interface.Controller.Master.RegisterJournalTemplate
    ( RegisterJournalTemplateField (..)
    , registerJournalTemplateUseCase
    )
import Interface.Forms.Definition
import Interface.Presenter.Master.ApplyJournalTemplate (presentApplyJournalTemplate)
import Interface.Presenter.Master.ChangeJournalTemplate (presentChangeJournalTemplate)
import Interface.Presenter.Master.DeactivateJournalTemplate (presentDeactivateJournalTemplate)
import Interface.Presenter.Master.ReactivateJournalTemplate (presentReactivateJournalTemplate)
import Interface.Presenter.Master.RegisterJournalTemplate (presentRegisterJournalTemplate)


registerJournalTemplateForm :: FormDefinition RegisterJournalTemplateField
registerJournalTemplateForm =
    masterDefinition
        registerJournalTemplateTitle
        registerJournalTemplateFieldLabel
        presentRegisterJournalTemplate
        registerJournalTemplateUseCase


changeJournalTemplateForm :: FormDefinition ChangeJournalTemplateField
changeJournalTemplateForm =
    masterDefinition
        changeJournalTemplateTitle
        changeJournalTemplateFieldLabel
        presentChangeJournalTemplate
        changeJournalTemplateUseCase


deactivateJournalTemplateForm :: FormDefinition DeactivateJournalTemplateField
deactivateJournalTemplateForm =
    masterDefinition
        deactivateJournalTemplateTitle
        deactivateJournalTemplateFieldLabel
        presentDeactivateJournalTemplate
        deactivateJournalTemplateUseCase


reactivateJournalTemplateForm :: FormDefinition ReactivateJournalTemplateField
reactivateJournalTemplateForm =
    masterDefinition
        reactivateJournalTemplateTitle
        reactivateJournalTemplateFieldLabel
        presentReactivateJournalTemplate
        reactivateJournalTemplateUseCase


applyJournalTemplateForm :: FormDefinition ApplyJournalTemplateField
applyJournalTemplateForm =
    masterDefinition
        applyJournalTemplateTitle
        applyJournalTemplateFieldLabel
        presentApplyJournalTemplate
        applyJournalTemplateUseCase
