-- | 事業所・取引先・仕訳の型の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Master (masterWrite) where

import Application.Command.Master.ApplyJournalTemplate (applyJournalTemplate)
import Application.Command.Master.ChangeCounterparty (changeCounterparty)
import Application.Command.Master.ChangeJournalTemplate (changeJournalTemplate)
import Application.Command.Master.ChangeOffice (changeOffice)
import Application.Command.Master.CloseOffice (closeOffice)
import Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Application.Command.Master.DeactivateJournalTemplate (deactivateJournalTemplate)
import Application.Command.Master.ReactivateCounterparty (reactivateCounterparty)
import Application.Command.Master.ReactivateJournalTemplate (reactivateJournalTemplate)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Command.Master.SetPrimaryOffice (setPrimaryOffice)
import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateResponse (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyResponse (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateResponse (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeResponse (..))
import Application.Port.Master.CloseOffice (CloseOfficeResponse (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyResponse (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateResponse (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyResponse (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateResponse (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyResponse (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateResponse (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeResponse (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Master
import Interface.Controller.Book.Operate.Write


masterWrite :: MasterOperation -> Write
masterWrite = \case
    RegisterOfficeOp r -> Write (with registerOffice r) OfficeRegistered (pure . responseOffice) none
    ChangeOfficeOp r -> Write (with changeOffice r) OfficeChanged (pure . responseChangedOffice) none
    SetPrimaryOfficeOp r -> Write (with setPrimaryOffice r) OfficePrimarySet (pure . responsePrimaryOffice) none
    CloseOfficeOp r -> Write (with closeOffice r) OfficeClosed (pure . responseClosedOffice) none
    RegisterCounterpartyOp r ->
        Write (with registerCounterparty r) CounterpartyRegistered (pure . responseCounterparty) none
    ChangeCounterpartyOp r ->
        Write (with changeCounterparty r) CounterpartyChanged (pure . responseChangedCounterparty) none
    DeactivateCounterpartyOp r ->
        Write (with deactivateCounterparty r) CounterpartyDeactivated (pure . responseDeactivated) none
    ReactivateCounterpartyOp r ->
        Write (with reactivateCounterparty r) CounterpartyReactivated (pure . responseReactivated) none
    RegisterJournalTemplateOp r ->
        Write (with registerJournalTemplate r) TemplateRegistered (pure . responseJournalTemplate) none
    ChangeJournalTemplateOp r ->
        Write (with changeJournalTemplate r) TemplateChanged (pure . responseChangedJournalTemplate) none
    DeactivateJournalTemplateOp r ->
        Write
            (with deactivateJournalTemplate r)
            TemplateDeactivated
            (pure . responseDeactivatedJournalTemplate)
            none
    ReactivateJournalTemplateOp r ->
        Write
            (with reactivateJournalTemplate r)
            TemplateReactivated
            (pure . responseReactivatedJournalTemplate)
            none
    ApplyJournalTemplateOp r ->
        Write (with applyJournalTemplate r) TemplateApplied (pure . responseTemplateDraftEntry) none
