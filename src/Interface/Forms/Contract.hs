-- | 契約と期限の入力欄の画面（FR-MST-008）。
module Interface.Forms.Contract
    ( registerContractForm
    , changeContractForm
    , terminateContractForm
    , linkContractEvidenceForm
    , unlinkContractEvidenceForm
    , completeDeadlineForm
    , reopenDeadlineForm
    )
where

import Interface.Catalog.Contract.ChangeContract (changeContractFieldLabel, changeContractTitle)
import Interface.Catalog.Contract.LinkContractEvidence
    ( linkContractEvidenceFieldLabel
    , linkContractEvidenceTitle
    )
import Interface.Catalog.Contract.RegisterContract
    ( registerContractFieldLabel
    , registerContractTitle
    )
import Interface.Catalog.Contract.TerminateContract
    ( terminateContractFieldLabel
    , terminateContractTitle
    )
import Interface.Catalog.Contract.UnlinkContractEvidence
    ( unlinkContractEvidenceFieldLabel
    , unlinkContractEvidenceTitle
    )
import Interface.Catalog.Deadline.CompleteDeadline
    ( completeDeadlineFieldLabel
    , completeDeadlineTitle
    )
import Interface.Catalog.Deadline.ReopenDeadline (reopenDeadlineFieldLabel, reopenDeadlineTitle)
import Interface.Controller.Contract.ChangeContract
    ( ChangeContractField (..)
    , changeContractUseCase
    )
import Interface.Controller.Contract.LinkContractEvidence
    ( LinkContractEvidenceField (..)
    , linkContractEvidenceUseCase
    )
import Interface.Controller.Contract.RegisterContract
    ( RegisterContractField (..)
    , registerContractUseCase
    )
import Interface.Controller.Contract.TerminateContract
    ( TerminateContractField (..)
    , terminateContractUseCase
    )
import Interface.Controller.Contract.UnlinkContractEvidence
    ( UnlinkContractEvidenceField (..)
    , unlinkContractEvidenceUseCase
    )
import Interface.Controller.Deadline.CompleteDeadline
    ( CompleteDeadlineField (..)
    , completeDeadlineUseCase
    )
import Interface.Controller.Deadline.ReopenDeadline
    ( ReopenDeadlineField (..)
    , reopenDeadlineUseCase
    )
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Forms.Definition
import Interface.Presenter.Contract.ChangeContract (presentChangeContract)
import Interface.Presenter.Contract.LinkContractEvidence (presentLinkContractEvidence)
import Interface.Presenter.Contract.RegisterContract (presentRegisterContract)
import Interface.Presenter.Contract.TerminateContract (presentTerminateContract)
import Interface.Presenter.Contract.UnlinkContractEvidence (presentUnlinkContractEvidence)
import Interface.Presenter.Deadline.CompleteDeadline (presentCompleteDeadline)
import Interface.Presenter.Deadline.ReopenDeadline (presentReopenDeadline)


registerContractForm :: FormDefinition RegisterContractField
registerContractForm =
    ( masterDefinition
        registerContractTitle
        registerContractFieldLabel
        presentRegisterContract
        registerContractUseCase
    ) {
        definedLookup = \case
            RegisterContractCounterparty -> Just Counterparties
            _ -> Nothing
        }


changeContractForm :: FormDefinition ChangeContractField
changeContractForm =
    ( masterDefinition
        changeContractTitle
        changeContractFieldLabel
        presentChangeContract
        changeContractUseCase
    ) {
        definedLookup = \case
            ChangeContractCounterparty -> Just Counterparties
            _ -> Nothing
        }


terminateContractForm :: FormDefinition TerminateContractField
terminateContractForm =
    masterDefinition
        terminateContractTitle
        terminateContractFieldLabel
        presentTerminateContract
        terminateContractUseCase


linkContractEvidenceForm :: FormDefinition LinkContractEvidenceField
linkContractEvidenceForm =
    masterDefinition
        linkContractEvidenceTitle
        linkContractEvidenceFieldLabel
        presentLinkContractEvidence
        linkContractEvidenceUseCase


unlinkContractEvidenceForm :: FormDefinition UnlinkContractEvidenceField
unlinkContractEvidenceForm =
    masterDefinition
        unlinkContractEvidenceTitle
        unlinkContractEvidenceFieldLabel
        presentUnlinkContractEvidence
        unlinkContractEvidenceUseCase


completeDeadlineForm :: FormDefinition CompleteDeadlineField
completeDeadlineForm =
    masterDefinition
        completeDeadlineTitle
        completeDeadlineFieldLabel
        presentCompleteDeadline
        completeDeadlineUseCase


reopenDeadlineForm :: FormDefinition ReopenDeadlineField
reopenDeadlineForm =
    masterDefinition
        reopenDeadlineTitle
        reopenDeadlineFieldLabel
        presentReopenDeadline
        reopenDeadlineUseCase
