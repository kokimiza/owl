{-# LANGUAGE TemplateHaskell #-}

{- | 文言：マスタ画面（設計書 11.7、FR-MST-006）。
文言の正本は @messages/master/master-list/@ の JSON 定義。
-}
module Interface.Catalog.Master.MasterList
    ( MasterText (..)
    , masterText
    , indentBy
    , listed
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Management.Tags (TaxTreatment (..))
import Domain.Master.Counterparty (CounterpartyRole (..))
import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.MasterList (MasterTab (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/master-list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data MasterText
    = MasterTitle
    | TabName MasterTab
    | ElementName AccountType
    | -- 列の見出し
      CodeColumn
    | NameColumn
    | KindColumn
    | SubaccountColumn
    | StatusColumn
    | OpenedColumn
    | ClosedColumn
    | PrimaryColumn
    | AboveColumn
    | KanaColumn
    | RegistrationColumn
    | RolesColumn
    | SearchTermsColumn
    | DescriptionColumn
    | LinesColumn
    | BalanceColumn
    | NormalSideColumn
    | TaxColumn
    | PresentationColumn
    | PaymentTermsColumn
    | InvoiceCheckedColumn
    | TitleColumn
    | ContractKindColumn
    | CounterpartyColumn
    | PeriodColumn
    | NoticeColumn
    | PaymentColumn
    | EvidenceColumn
    | DueColumn
    | CategoryColumn
    | BasisColumn
    | AmountColumn
    | -- 値
      SummaryKind
    | PostableKind
    | SubaccountKind
    | SubaccountRequired
    | SubaccountOptional
    | ActiveStatus
    | InactiveStatus
    | PrimaryMark
    | TopDepartment
    | OutOfHierarchyMark
    | RoleName CounterpartyRole
    | NoValue
    | -- 空の一覧
      NoCounterpartiesYet
    | NoOfficesYet
    | NoDepartmentsYet
    | NoAccountsYet
    | NoTemplatesYet
    | NoContractsYet
    | NoDeadlinesYet
    | TemplateLineCount Int
    | SideName Side
    | TaxName TaxTreatment
    | InvoiceUnchecked
    deriving stock (Eq, Show)


masterText :: Language -> MasterText -> Text
masterText lang = \case
    MasterTitle -> masterTitle (localeOf lang)
    TabName OfficesTab -> tabNameOfficesTab (localeOf lang)
    TabName DepartmentsTab -> tabNameDepartmentsTab (localeOf lang)
    TabName AccountsTab -> tabNameAccountsTab (localeOf lang)
    TabName CounterpartiesTab -> tabNameCounterpartiesTab (localeOf lang)
    TabName TemplatesTab -> tabNameTemplatesTab (localeOf lang)
    TabName ContractsTab -> tabNameContractsTab (localeOf lang)
    TabName DeadlinesTab -> tabNameDeadlinesTab (localeOf lang)
    ElementName Asset -> elementNameAsset (localeOf lang)
    ElementName Liability -> elementNameLiability (localeOf lang)
    ElementName Equity -> elementNameEquity (localeOf lang)
    ElementName Income -> elementNameIncome (localeOf lang)
    ElementName Expense -> elementNameExpense (localeOf lang)
    CodeColumn -> columnCodeColumn (localeOf lang)
    NameColumn -> columnNameColumn (localeOf lang)
    KindColumn -> columnKindColumn (localeOf lang)
    SubaccountColumn -> columnSubaccountColumn (localeOf lang)
    StatusColumn -> columnStatusColumn (localeOf lang)
    OpenedColumn -> columnOpenedColumn (localeOf lang)
    ClosedColumn -> columnClosedColumn (localeOf lang)
    AboveColumn -> columnAboveColumn (localeOf lang)
    PrimaryColumn -> columnPrimaryColumn (localeOf lang)
    KanaColumn -> columnKanaColumn (localeOf lang)
    RegistrationColumn -> columnRegistrationColumn (localeOf lang)
    RolesColumn -> columnRolesColumn (localeOf lang)
    SearchTermsColumn -> columnSearchTermsColumn (localeOf lang)
    DescriptionColumn -> columnDescriptionColumn (localeOf lang)
    LinesColumn -> columnLinesColumn (localeOf lang)
    BalanceColumn -> columnBalanceColumn (localeOf lang)
    NormalSideColumn -> columnNormalSideColumn (localeOf lang)
    TaxColumn -> columnTaxColumn (localeOf lang)
    PresentationColumn -> columnPresentationColumn (localeOf lang)
    PaymentTermsColumn -> columnPaymentTermsColumn (localeOf lang)
    InvoiceCheckedColumn -> columnInvoiceCheckedColumn (localeOf lang)
    TitleColumn -> columnTitleColumn (localeOf lang)
    ContractKindColumn -> columnKindColumn (localeOf lang)
    CounterpartyColumn -> columnCounterpartyColumn (localeOf lang)
    PeriodColumn -> columnPeriodColumn (localeOf lang)
    NoticeColumn -> columnNoticeColumn (localeOf lang)
    PaymentColumn -> columnPaymentColumn (localeOf lang)
    EvidenceColumn -> columnEvidenceColumn (localeOf lang)
    DueColumn -> columnDueColumn (localeOf lang)
    CategoryColumn -> columnCategoryColumn (localeOf lang)
    BasisColumn -> columnBasisColumn (localeOf lang)
    AmountColumn -> columnAmountColumn (localeOf lang)
    SummaryKind -> valueSummaryKind (localeOf lang)
    PostableKind -> valuePostableKind (localeOf lang)
    SubaccountKind -> valueSubaccountKind (localeOf lang)
    SubaccountRequired -> valueSubaccountRequired (localeOf lang)
    SubaccountOptional -> valueSubaccountOptional (localeOf lang)
    ActiveStatus -> valueActiveStatus (localeOf lang)
    InactiveStatus -> valueInactiveStatus (localeOf lang)
    TopDepartment -> valueTopDepartment (localeOf lang)
    OutOfHierarchyMark -> valueOutOfHierarchy (localeOf lang)
    PrimaryMark -> valuePrimaryMark (localeOf lang)
    RoleName Customer -> roleNameCustomer (localeOf lang)
    RoleName Supplier -> roleNameSupplier (localeOf lang)
    RoleName Other -> roleNameOther (localeOf lang)
    NoValue -> valueNoValue (localeOf lang)
    NoCounterpartiesYet -> emptyNoCounterpartiesYet (localeOf lang)
    NoOfficesYet -> emptyNoOfficesYet (localeOf lang)
    NoDepartmentsYet -> emptyNoDepartmentsYet (localeOf lang)
    NoAccountsYet -> emptyNoAccountsYet (localeOf lang)
    NoTemplatesYet -> emptyNoTemplatesYet (localeOf lang)
    NoContractsYet -> emptyNoContractsYet (localeOf lang)
    NoDeadlinesYet -> emptyNoDeadlinesYet (localeOf lang)
    TemplateLineCount n -> valueTemplateLineCount (localeOf lang) n
    SideName Debit -> valueSideDebit (localeOf lang)
    SideName Credit -> valueSideCredit (localeOf lang)
    TaxName StandardRated -> valueTaxStandardRated (localeOf lang)
    TaxName ReducedFood -> valueTaxReducedFood (localeOf lang)
    TaxName ReducedNewspaper -> valueTaxReducedNewspaper (localeOf lang)
    TaxName NonTaxable -> valueTaxNonTaxable (localeOf lang)
    TaxName NotSubjectToTax -> valueTaxNotSubjectToTax (localeOf lang)
    TaxName ExportExempt -> valueTaxExportExempt (localeOf lang)
    TaxName TreatmentUnconfirmed -> valueTaxUnconfirmed (localeOf lang)
    InvoiceUnchecked -> valueInvoiceUnchecked (localeOf lang)


-- | 科目表の階層の字下げ（1 段に 2 文字）。
indentBy :: Int -> Text -> Text
indentBy depth t = T.replicate (2 * depth) " " <> t


-- | 一つの欄に並べる複数の値（取引の区分など）。
listed :: Language -> [Text] -> Text
listed lang = T.intercalate (listedSeparator (localeOf lang))
