{- | プレゼンター：マスタ画面（設計書 11.7、FR-MST-002、FR-MST-006）。
選んだタブの読み取りモデル（'Query.MasterView'）を表の行にする。
-}
module Interface.Presenter.Master.MasterList
    ( MasterScreen (..)
    , MasterRow (..)
    , MasterItem (..)
    , presentMaster
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayContractIn
    , displayCounterpartyIn
    , displayDeadlineKey
    , displayDepartmentIn
    , displayJournalTemplateIn
    , displayOfficeIn
    )
import Domain.Book
    ( BookState
    , bookChart
    , bookContracts
    , bookCounterparties
    , bookJournalTemplates
    , bookManagement
    , bookOffices
    )
import Domain.Book.Account (SubaccountRequirement (..))
import Domain.Contract
    ( Contract
    , ContractInput (..)
    , PaymentTerms (..)
    , contractContent
    , contractId
    , cycleMonths
    , noticeDeadline
    )
import Domain.Deadline (Deadline (..))
import Domain.LegalRule (ReviewStatus (..), ruleSetVersionText)
import Domain.Management
    ( departmentClosedOn
    , departmentCode
    , departmentContent
    , departmentId
    , departmentName
    , departmentOpenedOn
    , findDepartment
    )
import Domain.Shared.Money (minor)
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Keys (hintParts, masterKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.MasterList
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Master.JournalTemplateForm (formatTemplateLines)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Contract.List (contractKindText, contractStateText)
import Interface.Presenter.Deadline.List
    ( PaymentCells (..)
    , deadlineCategoryText
    , deadlineStateText
    , paymentCells
    )
import Query.ContractView (ContractRow (..), contractView)
import Query.DeadlineView (DeadlineView (..), DueItem (..), deadlineOutlook)
import Query.DepartmentTree
import Query.MasterView
import Query.ScheduleView (viewContract)

import Domain.Master.Counterparty qualified as Counterparty
import Interface.Catalog.Contract.List qualified as ContractText
import Interface.Catalog.Deadline.List qualified as DeadlineText


-- | 表の行：会計要素などの見出しと、項目の行（列は見出しと同じ数）。項目の行は、編集に使う項目を持つ。
data MasterRow
    = SectionRow Text
    | ItemRow MasterItem [Text]
    deriving stock (Eq, Show)


-- | 行の項目。拠点・取引先は短縮 ID（帳簿内で一意な表示形式）と一緒に持つ。
data MasterItem
    = OfficeItem Text OfficeRow
    | -- | 部門の短縮 ID・上の部門の短縮 ID
      DepartmentItem Text (Maybe Text)
    | AccountItem ChartRow
    | CounterpartyItem Text CounterpartyRow
    | -- | 短縮 ID・行・明細の欄の初期値（取引先の表示形式を含む）
      TemplateItem Text JournalTemplateRow Text
    | -- | 短縮 ID・行（取引先の表示形式を含む）
      ContractItem Text ContractRow (Maybe Text)
    | -- | 期限の識別子・期限
      DeadlineItem Text Deadline
    | -- | 契約の短縮 ID・返済の回を持つ契約
      PaymentItem Text Contract
    deriving stock (Eq, Show)


-- | 題・タブ（名前と選択中か）・列の見出し・行・空のときの案内・操作の案内。
data MasterScreen = MasterScreen {
    masterTitle :: Text
    , masterTabs :: [(Text, Bool)]
    , masterHeader :: [Text]
    , masterRows :: [MasterRow]
    , masterNotice :: Maybe Text
    -- ^ 表の上に示す注意（規則の組が未採用で税務の期限を出せない等）。
    , masterEmpty :: Maybe Text
    , masterHelp :: [Text]
    }
    deriving stock (Eq, Show)


presentMaster :: Language -> Day -> MasterTab -> BookState -> MasterScreen
presentMaster lang today tab book =
    MasterScreen
        (say MasterTitle)
        [(say (TabName t), t == tab) | t <- [minBound .. maxBound]]
        (map say header)
        rows
        notice
        (if null rows then Just (say emptyText) else Nothing)
        (hintParts (keyHints (masterKeys lang tab)))
    where
        say = masterText lang
        (header, rows, notice, emptyText) = case tab of
            OfficesTab ->
                ( [NameColumn, OpenedColumn, ClosedColumn, PrimaryColumn]
                , map officeCells (officeView (bookOffices book))
                , Nothing
                , NoOfficesYet
                )
            DepartmentsTab ->
                ( [CodeColumn, NameColumn, AboveColumn, OpenedColumn, ClosedColumn]
                , map departmentCells (departmentTree today (bookManagement book))
                , Nothing
                , NoDepartmentsYet
                )
            AccountsTab ->
                (
                    [ CodeColumn
                    , NameColumn
                    , KindColumn
                    , SubaccountColumn
                    , BalanceColumn
                    , NormalSideColumn
                    , TaxColumn
                    , PresentationColumn
                    , StatusColumn
                    ]
                , concatMap chartSection (chartViewWithBalances today book)
                , Nothing
                , NoAccountsYet
                )
            CounterpartiesTab ->
                (
                    [ NameColumn
                    , KanaColumn
                    , RegistrationColumn
                    , RolesColumn
                    , PaymentTermsColumn
                    , InvoiceCheckedColumn
                    , StatusColumn
                    ]
                , map counterpartyCells (counterpartyView (bookCounterparties book))
                , Nothing
                , NoCounterpartiesYet
                )
            TemplatesTab ->
                ( [NameColumn, SearchTermsColumn, DescriptionColumn, LinesColumn, StatusColumn]
                , map templateCells (journalTemplateView (bookChart book) (bookJournalTemplates book))
                , Nothing
                , NoTemplatesYet
                )
            ContractsTab ->
                (
                    [ TitleColumn
                    , ContractKindColumn
                    , CounterpartyColumn
                    , PeriodColumn
                    , NoticeColumn
                    , PaymentColumn
                    , EvidenceColumn
                    , StatusColumn
                    ]
                , map contractCells (contractView book)
                , Nothing
                , NoContractsYet
                )
            DeadlinesTab ->
                ( [DueColumn, TitleColumn, CategoryColumn, BasisColumn, AmountColumn, StatusColumn]
                , deadlineRows
                , deadlineNotice
                , NoDeadlinesYet
                )
        status active = say (if active then ActiveStatus else InactiveStatus)
        orNone :: (a -> Text) -> Maybe a -> Text
        orNone = maybe (say NoValue)
        officeCells o =
            ItemRow
                (OfficeItem (displayOfficeIn (bookOffices book) (officeRowId o)) o)
                [ officeRowName o
                , T.show (officeOpenedOn o)
                , orNone T.show (officeClosedOn o)
                , if officePrimary o then say PrimaryMark else mempty
                ]
        departmentCells (DepartmentRow d place) =
            ItemRow
                (DepartmentItem (departmentRef (departmentId d)) (above >>= fmap departmentRef))
                [ indentBy depth (departmentCode (departmentContent d))
                , departmentName (departmentContent d)
                , aboveText
                , T.show (departmentOpenedOn (departmentContent d))
                , orNone T.show (departmentClosedOn d)
                ]
            where
                departmentRef = displayDepartmentIn (bookManagement book)
                (depth, above, aboveText) = case place of
                    PlacedAt n parent -> (n, Just parent, maybe (say TopDepartment) nameOf parent)
                    NoHierarchyYet -> (0, Nothing, say NoValue)
                    OutOfHierarchy -> (0, Nothing, say OutOfHierarchyMark)
                nameOf i = foldMap (departmentName . departmentContent) (findDepartment i (bookManagement book))
        chartSection sec =
            SectionRow (say (ElementName (sectionElement sec)))
                : map (chartCells (sectionElement sec)) (sectionRows sec)
        chartCells element r =
            ItemRow
                (AccountItem r)
                [ indentBy (chartDepth r) (chartCode r)
                , chartName r
                , say kind
                , maybe mempty say requirement
                , groupDigits (chartBalance r)
                , maybe (say NoValue) (say . SideName) (chartNormalSide r)
                , maybe (say NoValue) (say . TaxName) (chartTaxTreatment r)
                , if T.null (chartPresentation r)
                    then say (ElementName element)
                    else chartPresentation r
                , status (chartActive r)
                ]
            where
                (kind, requirement) = case chartKind r of
                    SummaryAccount -> (SummaryKind, Nothing)
                    PostableAccount Required -> (PostableKind, Just SubaccountRequired)
                    PostableAccount Optional -> (PostableKind, Just SubaccountOptional)
                    SubaccountRow -> (SubaccountKind, Nothing)
        counterpartyCells c =
            ItemRow
                (CounterpartyItem (displayCounterpartyIn (bookCounterparties book) (counterpartyRowId c)) c)
                [ counterpartyRowName c
                , orNone id (counterpartyRowKana c)
                , orNone id (counterpartyRowRegistration c)
                , listed lang (map (say . RoleName) (counterpartyRowRoles c))
                , orNone id (counterpartyRowPaymentTerms c)
                , maybe (say InvoiceUnchecked) T.show (counterpartyRowInvoiceCheckedOn c)
                , status (counterpartyRowActive c)
                ]

        templateLineText line =
            T.unwords $
                [ say (SideName (templateLineSide line))
                , templateLineAccountCode line
                , templateLineAccountName line
                ]
                    <> maybe [] pure (templateLineSubaccountCode line)
                    <> maybe [] (pure . groupDigits) (templateLineAmount line)
                    <> maybe [] pure counterpartyName
            where
                counterpartyName =
                    Counterparty.counterpartyName . Counterparty.counterpartyContent
                        <$> (templateLineCounterparty line >>= flip Counterparty.findCounterparty (bookCounterparties book))
        templateCells t =
            ItemRow
                ( TemplateItem
                    (displayJournalTemplateIn (bookJournalTemplates book) (journalTemplateRowId t))
                    t
                    ( formatTemplateLines
                        [ ( templateLineAccountCode line
                          , templateLineSubaccountCode line
                          , templateLineSide line
                          , templateLineAmount line
                          , displayCounterpartyIn (bookCounterparties book) <$> templateLineCounterparty line
                          )
                        | line <- journalTemplateRowLines t
                        ]
                    )
                )
                [ journalTemplateRowName t
                , listed lang (journalTemplateRowSearchTerms t)
                , journalTemplateRowDescription t
                , listed lang (map templateLineText (journalTemplateRowLines t))
                , status (journalTemplateRowActive t)
                ]

        contractCells row =
            ItemRow
                ( ContractItem
                    (displayContractIn (bookContracts book) (contractId contract))
                    row
                    counterpartyRef
                )
                [ contractTitle content
                , contractKindText lang (contractKind content)
                , maybe (ContractText.noCounterpartyText lang) id (rowCounterpartyName row)
                , periodText
                , noticeText'
                , paymentText'
                , ContractText.evidenceCountText lang (rowEvidenceCount row)
                , contractStateText lang today contract
                ]
            where
                contract = rowContract row
                content = contractContent contract
                counterpartyRef =
                    displayCounterpartyIn (bookCounterparties book)
                        <$> contractCounterparty content
                periodText = case contractEndsOn content of
                    Nothing -> ContractText.openEndedText lang (T.show (contractStartsOn content))
                    Just end ->
                        ContractText.periodText lang (T.show (contractStartsOn content)) (T.show end)
                noticeText' = case noticeDeadline contract of
                    Nothing -> ContractText.noticeNoneText lang
                    Just due -> T.show due
                paymentText' = case contractPayment content of
                    Nothing -> ContractText.paymentNoneText lang
                    Just terms ->
                        ContractText.paymentShortText
                            lang
                            (groupDigits (minor (paymentAmount terms)))
                            (cycleText (cycleMonths (paymentCycle terms)))
                cycleText 1 = ContractText.cycleMonthlyText lang
                cycleText months = ContractText.cycleMonthsText lang months
        deadlineRows = map dueCells (viewDueItems deadlines)
        deadlineNotice = case warnings of
            [] -> Nothing
            _ -> Just (T.unwords warnings)
            where
                warnings =
                    [ DeadlineText.missingRulesText lang (ruleSetVersionText version)
                    | version <- viewMissingRuleSets deadlines
                    ]
                        <> [DeadlineText.noTaxpayerText lang | not (viewHasTaxpayer deadlines)]
                        <> [ DeadlineText.notInBusinessText lang (taxPeriodText period)
                           | period <- viewUnjudgedPeriods deadlines
                           ]
        deadlines =
            deadlineOutlook today book
        dueCells = \case
            DueDeadline deadline -> deadlineCells deadline
            DuePayment schedule line ->
                let
                    shown = paymentCells lang schedule line
                    contract = viewContract schedule
                in
                    ItemRow
                        (PaymentItem (displayContractIn (bookContracts book) (contractId contract)) contract)
                        (map ($ shown) [paymentDue, paymentTitle, paymentCategory, paymentBasis, paymentShown, paymentState])
        deadlineCells deadline =
            ItemRow
                (DeadlineItem (displayDeadlineKey book (deadlineKey deadline)) deadline)
                [ T.show (deadlineDueOn deadline)
                , deadlineTitle deadline
                , deadlineCategoryText lang (deadlineCategory deadline)
                , basisText
                , maybe (say NoValue) (groupDigits . minor) (deadlineAmount deadline)
                , deadlineStateText lang today deadline
                ]
            where
                basisText = case (deadlineBasis deadline, deadlineRuleVersion deadline, deadlineRuleReview deadline) of
                    (Just provision, Just version, Just review) ->
                        DeadlineText.basisRuleText lang provision version (reviewText review)
                    _ -> DeadlineText.basisContractText lang
                reviewText review = case review of
                    PrimarySourceChecked -> DeadlineText.reviewCheckedText lang
                    Draft -> DeadlineText.reviewDraftText lang
