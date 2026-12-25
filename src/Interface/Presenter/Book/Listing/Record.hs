-- | 記録の一覧と、一件の詳細
module Interface.Presenter.Book.Listing.Record
    ( presentRecords
    , presentRecord
    , journalLinesOf
    , factDetail
    , policyDetail
    , evidenceDetail
    , importDetail
    , assetDetail
    , reconciliationDetail
    , reportDetail
    )
where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book
import Domain.Book.Account (findAccount)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Book.Listing.Record.Fact
import Interface.Presenter.Book.Listing.Record.Holding
import Interface.Presenter.Master.MasterList
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain
import Query.FinancialView
import Query.Traceability

import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Policy qualified as Policy
import Domain.Reconciliation qualified as Rec
import Domain.Reporting qualified as Report
import Query.MasterView qualified as MasterView


-- 記録の一覧と詳細 -----------------------------------------------------------

presentRecords :: Language -> BookState -> [NodeSummary] -> [Text]
presentRecords lang state summaries =
    table
        lang
        [IdColumn, KindColumn, DateColumn, LabelColumn, AmountColumn, StatusColumn]
        [ [ displayNode state (summaryRef s)
          , kindWord lang (summaryKind s)
          , orNone lang T.show (summaryDate s)
          , labelText lang (summaryLabel s)
          , orNone lang yen (summaryAmount s)
          , statusWord lang (summaryStatus s)
          ]
        | s <- summaries
        ]


-- | 一件の詳細：種類ごとの項目に続けて、由来と関係を示す。
presentRecord :: Language -> Day -> BookState -> NodeRef -> [Text] -> [Text]
presentRecord lang today state ref explained = detail <> explained
    where
        detail = case ref of
            TemplateNodeRef _ -> masterDetail TemplatesTab
            FigureNode _ -> []
            EntityNode entity -> case entity of
                RefJournal i -> say lang LinesHeading : journalLinesOf lang [r | r <- journalBook state, bookEntry r == i]
                RefFact i -> foldMap (factDetail lang state) (Fact.findFact i (bookFacts state))
                RefPolicy i -> foldMap (policyDetail lang) (Policy.findPolicyVersion i (bookPolicies state))
                RefEvidence i -> evidenceDetail lang today state i
                RefImport i -> foldMap (importDetail lang state) (Ingestion.findImport i (bookIngestion state))
                RefResource i -> foldMap (assetDetail lang today state) (Asset.findResource i (bookAssets state))
                RefReconciliation i ->
                    foldMap (reconciliationDetail lang state) (Rec.findReconciliation i (bookReconciliation state))
                RefReport i -> foldMap (reportDetail lang) (Report.findReport i (bookReports state))
                RefOffice _ -> masterDetail OfficesTab
                RefCounterparty _ -> masterDetail CounterpartiesTab
                RefAccount i -> accountDetail (accountCode i)
                RefSubaccount _ -> []
                _ -> []
        accountCode i = maybe mempty Account.code (findAccount i (bookChart state))
        shown = displayNode state ref
        -- 一覧と同じ見出しと値を、項目の一覧として示す
        masterDetail tab =
            let
                screen = presentMaster lang today tab state
            in
                [ say lang (Pair label value)
                | ItemRow item cells <- masterRows screen
                , itemKey item == Just shown
                , (label, value) <- zip (masterHeader screen) cells
                ]
        accountDetail wanted =
            let
                screen = presentMaster lang today AccountsTab state
            in
                [ say lang (Pair label (T.strip value))
                | ItemRow (AccountItem row) cells <- masterRows screen
                , MasterView.chartCode row == wanted
                , not (isJust (MasterView.chartOwner row))
                , (label, value) <- zip (masterHeader screen) cells
                ]


journalLinesOf :: Language -> [JournalBookRow] -> [Text]
journalLinesOf lang rows =
    renderTable
        ( map
            (say lang)
            [ SideColumn
            , AccountColumn
            , SubaccountColumn
            , AmountColumn
            , CounterpartyColumn
            , DueColumn
            , MemoColumn
            ]
        )
        [ [ sideText lang line
          , T.concat [bookLineAccountCode line, nameSeparator, bookLineAccountName line]
          , orNone lang id (bookLineSubaccountName line)
          , groupDigits (bookLineAmount line)
          , orNone lang id (bookLineCounterparty line)
          , orNone lang T.show (bookLineDueDate line)
          , orNone lang id (bookLineMemo line)
          ]
        | row <- rows
        , line <- bookDebitLines row <> bookCreditLines row
        ]
