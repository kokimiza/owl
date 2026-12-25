-- | マスタ画面の操作で開く入力欄（FR-MST-008）。
module Interface.Forms.Master
    ( Opening (..)
    , masterForm
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book.Account (SubaccountRequirement (..))
import Domain.Contract (contractContent)
import Domain.Deadline (deadlineCompletedOn)
import Interface.Controller.Chart.AddAccount (addAccountFields)
import Interface.Controller.Chart.AddSubaccount (addSubaccountFields)
import Interface.Controller.Chart.ChangeSubaccount (changeSubaccountFields)
import Interface.Controller.Chart.DeactivateAccount (deactivateAccountFields)
import Interface.Controller.Chart.DeactivateSubaccount (deactivateSubaccountFields)
import Interface.Controller.Chart.MoveAccount (moveAccountFields)
import Interface.Controller.Chart.ReactivateAccount (reactivateAccountFields)
import Interface.Controller.Chart.ReactivateSubaccount (reactivateSubaccountFields)
import Interface.Controller.Chart.RenameAccount (renameAccountFields)
import Interface.Controller.Chart.SetSubaccountRequirement (setSubaccountRequirementFields)
import Interface.Controller.Contract.ChangeContract (changeContractFields)
import Interface.Controller.Contract.LinkContractEvidence (linkContractEvidenceFields)
import Interface.Controller.Contract.RegisterContract (registerContractFields)
import Interface.Controller.Contract.TerminateContract (terminateContractFields)
import Interface.Controller.Contract.UnlinkContractEvidence (unlinkContractEvidenceFields)
import Interface.Controller.Deadline.CompleteDeadline (completeDeadlineFields)
import Interface.Controller.Deadline.ReopenDeadline (reopenDeadlineFields)
import Interface.Controller.Management.CloseDepartment (closeDepartmentFields)
import Interface.Controller.Management.PlaceDepartment (placeDepartmentFields)
import Interface.Controller.Management.RegisterDepartment (registerDepartmentFields)
import Interface.Controller.Master.ApplyJournalTemplate (applyJournalTemplateFields)
import Interface.Controller.Master.ChangeCounterparty (changeCounterpartyFields)
import Interface.Controller.Master.ChangeJournalTemplate (changeJournalTemplateFields)
import Interface.Controller.Master.ChangeOffice (changeOfficeFields)
import Interface.Controller.Master.CloseOffice (closeOfficeFields)
import Interface.Controller.Master.DeactivateCounterparty (deactivateCounterpartyFields)
import Interface.Controller.Master.DeactivateJournalTemplate (deactivateJournalTemplateFields)
import Interface.Controller.Master.JournalTemplateForm (formatSearchTerms)
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Master.ReactivateCounterparty (reactivateCounterpartyFields)
import Interface.Controller.Master.ReactivateJournalTemplate (reactivateJournalTemplateFields)
import Interface.Controller.Master.RegisterCounterparty (registerCounterpartyFields)
import Interface.Controller.Master.RegisterJournalTemplate (registerJournalTemplateFields)
import Interface.Controller.Master.RegisterOffice (registerOfficeFields)
import Interface.Controller.Master.SetPrimaryOffice (setPrimaryOfficeFields)
import Interface.Forms.Kind
import Interface.Presenter.Master.MasterList (MasterItem (..))
import Query.ContractView (rowContract)
import Query.MasterView
    ( ChartRow (..)
    , ChartRowKind (..)
    , CounterpartyRow (..)
    , JournalTemplateRow (..)
    , OfficeRow (..)
    )


-- | 開く入力欄の画面と、欄の初期値。
data Opening where
    Opening :: Ord f => FormKind f -> [(f, Text)] -> Opening


{- | マスタ画面の操作で開く入力欄（FR-MST-008）。編集の操作は選んだ行の項目に対して行い、
項目がない（見出しの行・空の一覧）か、その項目に使えない操作なら 'Nothing'。
使用の停止と再開は、項目の今の状態で切り替える。拠点は閉鎖する（使用の再開はない）。
-}
masterForm :: Day -> MasterTab -> Maybe MasterItem -> MasterKey -> Maybe Opening
masterForm today tab item key = case (key, item) of
    (AddItem, _) -> case tab of
        OfficesTab -> Just (Opening RegisterOfficeForm (registerOfficeFields today))
        DepartmentsTab -> Just (Opening RegisterDepartmentForm (registerDepartmentFields today))
        AccountsTab -> Just (Opening AddAccountForm (addAccountFields parent))
        CounterpartiesTab -> Just (Opening RegisterCounterpartyForm registerCounterpartyFields)
        TemplatesTab -> Just (Opening RegisterJournalTemplateForm registerJournalTemplateFields)
        ContractsTab -> Just (Opening RegisterContractForm (registerContractFields today))
        DeadlinesTab -> Nothing
    (EditItem, Just (OfficeItem ref o)) ->
        Just
            ( Opening
                ChangeOfficeForm
                (changeOfficeFields ref (officeRowName o) (officeRowPostal o) (officeRowAddress o) (officeOpenedOn o))
            )
    (MakePrimary, Just (OfficeItem ref _)) -> Just (Opening SetPrimaryOfficeForm (setPrimaryOfficeFields ref))
    (ToggleItem, Just (OfficeItem ref _)) -> Just (Opening CloseOfficeForm (closeOfficeFields ref today))
    (ToggleItem, Just (DepartmentItem ref _)) -> Just (Opening CloseDepartmentForm (closeDepartmentFields ref today))
    (MoveItem, Just (DepartmentItem ref above)) ->
        Just (Opening PlaceDepartmentForm (placeDepartmentFields ref (fromMaybe mempty above) today))
    (EditItem, Just (AccountItem r)) -> Just case chartOwner r of
        Nothing -> Opening RenameAccountForm (renameAccountFields (chartCode r) (chartCode r) (chartName r))
        Just owner ->
            Opening
                ChangeSubaccountForm
                (changeSubaccountFields owner (chartCode r) (chartCode r) (chartName r))
    (ToggleItem, Just (AccountItem r)) -> Just case (chartOwner r, chartActive r) of
        (Nothing, True) -> Opening DeactivateAccountForm (deactivateAccountFields (chartCode r))
        (Nothing, False) -> Opening ReactivateAccountForm (reactivateAccountFields (chartCode r))
        (Just owner, True) -> Opening DeactivateSubaccountForm (deactivateSubaccountFields owner (chartCode r))
        (Just owner, False) -> Opening ReactivateSubaccountForm (reactivateSubaccountFields owner (chartCode r))
    (MoveItem, Just (AccountItem r))
        | chartKind r /= SubaccountRow -> Just (Opening MoveAccountForm (moveAccountFields (chartCode r)))
    (AddSubItem, Just (AccountItem r)) -> case (chartOwner r, chartKind r) of
        (Just owner, _) -> Just (Opening AddSubaccountForm (addSubaccountFields owner))
        (Nothing, PostableAccount _) -> Just (Opening AddSubaccountForm (addSubaccountFields (chartCode r)))
        _ -> Nothing
    (RequirementItem, Just (AccountItem r))
        | PostableAccount requirement <- chartKind r ->
            Just
                ( Opening
                    SetSubaccountRequirementForm
                    (setSubaccountRequirementFields (chartCode r) (requirement == Required))
                )
    (EditItem, Just (CounterpartyItem ref c)) ->
        Just
            ( Opening
                ChangeCounterpartyForm
                ( changeCounterpartyFields
                    ref
                    (counterpartyRowName c)
                    (counterpartyRowKana c)
                    (counterpartyRowRegistration c)
                    (counterpartyRowPaymentTerms c)
                    (counterpartyRowInvoiceCheckedOn c)
                    (counterpartyRowRoles c)
                )
            )
    (ToggleItem, Just (CounterpartyItem ref c))
        | counterpartyRowActive c ->
            Just (Opening DeactivateCounterpartyForm (deactivateCounterpartyFields ref))
        | otherwise -> Just (Opening ReactivateCounterpartyForm (reactivateCounterpartyFields ref))
    (EditItem, Just (TemplateItem ref t lines')) ->
        Just
            ( Opening
                ChangeJournalTemplateForm
                ( changeJournalTemplateFields
                    ref
                    (journalTemplateRowName t)
                    (formatSearchTerms (journalTemplateRowSearchTerms t))
                    (journalTemplateRowDescription t)
                    lines'
                )
            )
    (ToggleItem, Just (TemplateItem ref t _))
        | journalTemplateRowActive t ->
            Just (Opening DeactivateJournalTemplateForm (deactivateJournalTemplateFields ref))
        | otherwise ->
            Just (Opening ReactivateJournalTemplateForm (reactivateJournalTemplateFields ref))
    (ApplyItem, Just (TemplateItem ref t _)) ->
        Just
            ( Opening
                ApplyJournalTemplateForm
                (applyJournalTemplateFields ref today (journalTemplateRowDescription t))
            )
    (EditItem, Just (ContractItem ref row counterparty)) ->
        Just
            ( Opening
                ChangeContractForm
                (changeContractFields ref counterparty (contractContent (rowContract row)))
            )
    (ToggleItem, Just (ContractItem ref _ _)) ->
        Just (Opening TerminateContractForm (terminateContractFields ref today))
    (LinkEvidenceItem, Just (ContractItem ref _ _)) ->
        Just (Opening LinkContractEvidenceForm (linkContractEvidenceFields ref))
    (UnlinkEvidenceItem, Just (ContractItem ref _ _)) ->
        Just (Opening UnlinkContractEvidenceForm (unlinkContractEvidenceFields ref))
    (CompleteItem, Just (DeadlineItem ref deadline)) -> Just case deadlineCompletedOn deadline of
        Nothing -> Opening CompleteDeadlineForm (completeDeadlineFields ref today)
        Just _ -> Opening ReopenDeadlineForm (reopenDeadlineFields ref)
    _ -> Nothing
    where
        -- 集計用の科目を選んでいれば、その下に足す
        parent = case item of
            Just (AccountItem r) | chartKind r == SummaryAccount -> chartCode r
            _ -> mempty
