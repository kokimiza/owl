-- | 事業所・取引先・仕訳の型の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Master (MasterOperation (..)) where

import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateRequest (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyRequest (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateRequest (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeRequest (..))
import Application.Port.Master.CloseOffice (CloseOfficeRequest (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyRequest (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateRequest (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyRequest (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateRequest (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateRequest (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeRequest (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeRequest (..))


data MasterOperation
    = RegisterOfficeOp RegisterOfficeRequest
    | ChangeOfficeOp ChangeOfficeRequest
    | SetPrimaryOfficeOp SetPrimaryOfficeRequest
    | CloseOfficeOp CloseOfficeRequest
    | RegisterCounterpartyOp RegisterCounterpartyRequest
    | ChangeCounterpartyOp ChangeCounterpartyRequest
    | DeactivateCounterpartyOp DeactivateCounterpartyRequest
    | ReactivateCounterpartyOp ReactivateCounterpartyRequest
    | RegisterJournalTemplateOp RegisterJournalTemplateRequest
    | ChangeJournalTemplateOp ChangeJournalTemplateRequest
    | DeactivateJournalTemplateOp DeactivateJournalTemplateRequest
    | ReactivateJournalTemplateOp ReactivateJournalTemplateRequest
    | ApplyJournalTemplateOp ApplyJournalTemplateRequest
    deriving stock (Eq, Show)
