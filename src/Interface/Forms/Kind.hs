-- | 入力欄の画面の種類（設計書 11.2、FR-MST-008）。
module Interface.Forms.Kind (FormKind (..)) where

import Infrastructure.OpenBook
import Interface.Controller.Book.CreateBook (BookField)
import Interface.Controller.Book.Recovery (RecoveryField)
import Interface.Controller.Chart.AddAccount (AddAccountField (..))
import Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..))
import Interface.Controller.Chart.ChangeSubaccount (ChangeSubaccountField (..))
import Interface.Controller.Chart.DeactivateAccount (DeactivateAccountField (..))
import Interface.Controller.Chart.DeactivateSubaccount (DeactivateSubaccountField (..))
import Interface.Controller.Chart.MoveAccount (MoveAccountField (..))
import Interface.Controller.Chart.ReactivateAccount (ReactivateAccountField (..))
import Interface.Controller.Chart.ReactivateSubaccount (ReactivateSubaccountField (..))
import Interface.Controller.Chart.RenameAccount (RenameAccountField (..))
import Interface.Controller.Chart.SetSubaccountRequirement (SetSubaccountRequirementField (..))
import Interface.Controller.Contract.ChangeContract (ChangeContractField (..))
import Interface.Controller.Contract.LinkContractEvidence (LinkContractEvidenceField (..))
import Interface.Controller.Contract.RegisterContract (RegisterContractField (..))
import Interface.Controller.Contract.TerminateContract (TerminateContractField (..))
import Interface.Controller.Contract.UnlinkContractEvidence (UnlinkContractEvidenceField (..))
import Interface.Controller.Deadline.CompleteDeadline (CompleteDeadlineField (..))
import Interface.Controller.Deadline.ReopenDeadline (ReopenDeadlineField (..))
import Interface.Controller.Form (Form)
import Interface.Controller.Journal.ReverseJournal (ReversalField)
import Interface.Controller.Management.CloseDepartment (CloseDepartmentField (..))
import Interface.Controller.Management.PlaceDepartment (PlaceDepartmentField (..))
import Interface.Controller.Management.RegisterDepartment (RegisterDepartmentField (..))
import Interface.Controller.Master.ApplyJournalTemplate (ApplyJournalTemplateField (..))
import Interface.Controller.Master.ChangeCounterparty (ChangeCounterpartyField (..))
import Interface.Controller.Master.ChangeJournalTemplate (ChangeJournalTemplateField (..))
import Interface.Controller.Master.ChangeOffice (ChangeOfficeField (..))
import Interface.Controller.Master.CloseOffice (CloseOfficeField (..))
import Interface.Controller.Master.DeactivateCounterparty (DeactivateCounterpartyField (..))
import Interface.Controller.Master.DeactivateJournalTemplate (DeactivateJournalTemplateField (..))
import Interface.Controller.Master.ReactivateCounterparty (ReactivateCounterpartyField (..))
import Interface.Controller.Master.ReactivateJournalTemplate (ReactivateJournalTemplateField (..))
import Interface.Controller.Master.RegisterCounterparty (RegisterCounterpartyField (..))
import Interface.Controller.Master.RegisterJournalTemplate (RegisterJournalTemplateField (..))
import Interface.Controller.Master.RegisterOffice (RegisterOfficeField (..))
import Interface.Controller.Master.SetPrimaryOffice (SetPrimaryOfficeField (..))
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


-- | 入力の画面の種類。入力欄の型 @f@ を画面ごとに決める。
data FormKind f where
    BookForm :: FormKind BookField
    -- | 鍵のない帳簿のフォルダで帳簿の作成を送ったとき：示した復旧コードと、尋ねる語の場所と、確かめた後に送る帳簿の作成の入力
    RecoveryForm :: RecoveryCode -> RecoveryCheck -> Form BookField -> FormKind RecoveryField
    TransactionForm :: FormKind TransactionField
    ReversalForm :: FormKind ReversalField
    RegisterOfficeForm :: FormKind RegisterOfficeField
    ChangeOfficeForm :: FormKind ChangeOfficeField
    SetPrimaryOfficeForm :: FormKind SetPrimaryOfficeField
    CloseOfficeForm :: FormKind CloseOfficeField
    RegisterDepartmentForm :: FormKind RegisterDepartmentField
    CloseDepartmentForm :: FormKind CloseDepartmentField
    PlaceDepartmentForm :: FormKind PlaceDepartmentField
    RegisterCounterpartyForm :: FormKind RegisterCounterpartyField
    ChangeCounterpartyForm :: FormKind ChangeCounterpartyField
    DeactivateCounterpartyForm :: FormKind DeactivateCounterpartyField
    ReactivateCounterpartyForm :: FormKind ReactivateCounterpartyField
    AddAccountForm :: FormKind AddAccountField
    RenameAccountForm :: FormKind RenameAccountField
    MoveAccountForm :: FormKind MoveAccountField
    DeactivateAccountForm :: FormKind DeactivateAccountField
    ReactivateAccountForm :: FormKind ReactivateAccountField
    SetSubaccountRequirementForm :: FormKind SetSubaccountRequirementField
    AddSubaccountForm :: FormKind AddSubaccountField
    ChangeSubaccountForm :: FormKind ChangeSubaccountField
    DeactivateSubaccountForm :: FormKind DeactivateSubaccountField
    ReactivateSubaccountForm :: FormKind ReactivateSubaccountField
    RegisterJournalTemplateForm :: FormKind RegisterJournalTemplateField
    ChangeJournalTemplateForm :: FormKind ChangeJournalTemplateField
    DeactivateJournalTemplateForm :: FormKind DeactivateJournalTemplateField
    ReactivateJournalTemplateForm :: FormKind ReactivateJournalTemplateField
    ApplyJournalTemplateForm :: FormKind ApplyJournalTemplateField
    RegisterContractForm :: FormKind RegisterContractField
    ChangeContractForm :: FormKind ChangeContractField
    TerminateContractForm :: FormKind TerminateContractField
    LinkContractEvidenceForm :: FormKind LinkContractEvidenceField
    UnlinkContractEvidenceForm :: FormKind UnlinkContractEvidenceField
    CompleteDeadlineForm :: FormKind CompleteDeadlineField
    ReopenDeadlineForm :: FormKind ReopenDeadlineField


deriving stock instance Eq (FormKind f)


deriving stock instance Show (FormKind f)
