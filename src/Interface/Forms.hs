{- | 入力欄の画面の種類：画面ごとの入力欄の型・題・欄の名前・欄が受けるマスタ（FR-MST-007）と、送信。
帳簿の作成・取引の記録・仕訳の取消と、マスタの編集（FR-MST-008）。
-}
module Interface.Forms
    ( FormKind (..)
    , formTitle
    , formActivity
    , fieldLabel
    , fieldLookup
    , formPreface
    , submit
    , Opening (..)
    , masterForm
    )
where

import Data.Bifunctor (bimap)
import Data.Text (Text)

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Book.Recovery (hiddenRecoveryPreface)
import Interface.Catalog.Language (Language)
import Interface.Controller.Form (Form)
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Forms.Book
import Interface.Forms.Chart
import Interface.Forms.Contract
import Interface.Forms.Counterparty
import Interface.Forms.Definition
import Interface.Forms.Department
import Interface.Forms.Kind
import Interface.Forms.Master
import Interface.Forms.Office
import Interface.Forms.Template
import Interface.Presenter.Failure (labelsFor, presentFailure, presentFieldErrors)
import Interface.Presenter.Notice (Notice (..))


-- | 画面の種類ごとの定義。
definitionOf :: FormKind f -> FormDefinition f
definitionOf = \case
    RecoveryForm code check book -> recoveryForm code check book
    BookForm -> bookForm
    TransactionForm -> transactionForm
    ReversalForm -> reversalForm
    RegisterOfficeForm -> registerOfficeForm
    ChangeOfficeForm -> changeOfficeForm
    SetPrimaryOfficeForm -> setPrimaryOfficeForm
    CloseOfficeForm -> closeOfficeForm
    RegisterDepartmentForm -> registerDepartmentForm
    CloseDepartmentForm -> closeDepartmentForm
    PlaceDepartmentForm -> placeDepartmentForm
    RegisterCounterpartyForm -> registerCounterpartyForm
    ChangeCounterpartyForm -> changeCounterpartyForm
    DeactivateCounterpartyForm -> deactivateCounterpartyForm
    ReactivateCounterpartyForm -> reactivateCounterpartyForm
    AddAccountForm -> addAccountForm
    RenameAccountForm -> renameAccountForm
    MoveAccountForm -> moveAccountForm
    DeactivateAccountForm -> deactivateAccountForm
    ReactivateAccountForm -> reactivateAccountForm
    SetSubaccountRequirementForm -> setSubaccountRequirementForm
    AddSubaccountForm -> addSubaccountForm
    ChangeSubaccountForm -> changeSubaccountForm
    DeactivateSubaccountForm -> deactivateSubaccountForm
    ReactivateSubaccountForm -> reactivateSubaccountForm
    RegisterJournalTemplateForm -> registerJournalTemplateForm
    ChangeJournalTemplateForm -> changeJournalTemplateForm
    DeactivateJournalTemplateForm -> deactivateJournalTemplateForm
    ReactivateJournalTemplateForm -> reactivateJournalTemplateForm
    ApplyJournalTemplateForm -> applyJournalTemplateForm
    RegisterContractForm -> registerContractForm
    ChangeContractForm -> changeContractForm
    TerminateContractForm -> terminateContractForm
    LinkContractEvidenceForm -> linkContractEvidenceForm
    UnlinkContractEvidenceForm -> unlinkContractEvidenceForm
    CompleteDeadlineForm -> completeDeadlineForm
    ReopenDeadlineForm -> reopenDeadlineForm


formTitle :: Language -> FormKind f -> Text
formTitle lang kind = definedTitle (definitionOf kind) lang


-- | 入力欄の上に示す文（復旧コードの確認だけ。語は示さない）。
formPreface :: Language -> FormKind f -> [Text]
formPreface lang = \case
    RecoveryForm {} -> hiddenRecoveryPreface lang
    _ -> []


-- | 送ってから結果が出るまでの処理。
formActivity :: FormKind f -> Activity
formActivity = definedActivity . definitionOf


fieldLabel :: Language -> FormKind f -> f -> Text
fieldLabel lang kind = definedLabel (definitionOf kind) lang


-- | 欄が受けるマスタ。候補と @Ctrl+Space@ のマスタの参照はこの欄でだけ使える（FR-MST-007）。
fieldLookup :: FormKind f -> f -> Maybe Lookup
fieldLookup = definedLookup . definitionOf


{- | 入力欄を送る：コントローラーで詰め替え、ユースケースを実行して保存し、結果をプレゼンターで示す。
失敗したら帳簿は変わらず、セッションも返さない。
-}
submit :: Language -> OpenBook -> FormKind f -> Form f -> IO (Maybe OpenBook, Notice)
submit lang openedBook kind form = case definedAttempt (definitionOf kind) lang form of
    Decline notice -> pure (Nothing, notice)
    PrepareThen code book ->
        prepareBook openedBook code
            >>= either (pure . failed . NotSaved) (\prepared -> submit lang prepared BookForm book)
    Execute _ (Left errors) -> pure (Nothing, presentFieldErrors lang (fieldLabel lang kind) errors)
    Execute present (Right useCase) -> either failed (bimap Just present) <$> runUseCase openedBook useCase
    where
        failed e = (Nothing, presentFailure lang (labelsFor (openedState openedBook)) e)
