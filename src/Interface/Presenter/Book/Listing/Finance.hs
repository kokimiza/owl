-- | 固定資産の償却予定と、財務諸表・仕訳・元帳
module Interface.Presenter.Book.Listing.Finance
    ( presentSchedule
    , presentStatement
    , presentJournalTable
    , presentLedgerTable
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Context (findBookPeriod)
import Domain.Period.FiscalYear
import Domain.Shared.Id (PolicyRef, displayPolicyRef)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Finance.FinanceList (financeColumns)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Controller.Finance.FinanceList (FinanceTab (GeneralLedgerTab))
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Reporting.Figure (figureName)
import Query.FinancialView
import Query.StatementTable (StatementRow (..))

import Domain.Asset qualified as Asset
import Domain.Reporting qualified as Report


-- 固定資産・報告 -------------------------------------------------------------

-- | 償却の予定。月ごとの償却額と、予定どおりに償却したときの帳簿価額を、確定した償却があるかとともに示す。
presentSchedule :: Language -> BookState -> Asset.EconomicResource -> Asset.AssetValuation -> [Text]
presentSchedule lang state resource valuation =
    table
        lang
        [MonthColumn, ChargeColumn, CarryingColumn, PostedColumn]
        [ [ T.show (Asset.chargeMonth c)
          , yen (Asset.chargeAmount c)
          , yen (Asset.carryingAfter c)
          , yesNo lang (hasPosted (Asset.chargeMonth c))
          ]
        | c <- Asset.schedule (bookPolicies state) (bookLedger state) resource valuation
        ]
    where
        hasPosted month = case findBookPeriod state month of
            InPeriod period _ -> Asset.hasPostedDepreciation (Asset.resourceId resource) period (bookLedger state)
            NoFiscalYear -> False


-- | 確定していない報告。適用した方針と、下書きを含むか・確定していないことを必ず示す。
presentStatement
    :: Language -> Report.ReportKind -> [Text] -> Bool -> ([StatementRow], [PolicyRef]) -> [Text]
presentStatement lang kind scope drafts (rows, policies) =
    scope
        <> [say lang (PolicyNote (joinedText (map displayPolicyRef policies)))]
        <> tableOf
            lang
            (map (say lang) [NameColumn, DebitColumn, CreditColumn, AmountColumn])
            [ [ indented (statementDepth r) (figureName lang (statementKey r) (statementLabel r))
              , groupDigits (statementDebit r)
              , groupDigits (statementCredit r)
              , groupDigits (statementAmount r)
              ]
            | r <- rows
            ]
        -- 貸借対照表と損益計算書は、科目の通常の側を正で示す
        <> [say lang SignNote | kind == Report.TrialBalance]
        <> [say lang DraftsIncludedNote | drafts]
        <> [say lang ProvisionalNote]


presentJournalTable :: Language -> BookState -> [JournalBookRow] -> [Text]
presentJournalTable lang state rows =
    table
        lang
        [ IdColumn
        , DateColumn
        , SideColumn
        , AccountColumn
        , SubaccountColumn
        , AmountColumn
        , CounterpartyColumn
        , LabelColumn
        ]
        [ [ displayEntryIn (bookLedger state) (bookEntry row)
          , T.show (bookDate row)
          , sideText lang line
          , T.concat [bookLineAccountCode line, nameSeparator, bookLineAccountName line]
          , orNone lang id (bookLineSubaccountName line)
          , groupDigits (bookLineAmount line)
          , orNone lang id (bookLineCounterparty line)
          , bookDescription row
          ]
        | row <- rows
        , line <- bookDebitLines row <> bookCreditLines row
        ]


presentLedgerTable :: Language -> BookState -> [LedgerRow] -> [Text]
presentLedgerTable lang state rows =
    tableOf
        lang
        (say lang IdColumn : financeColumns lang GeneralLedgerTab)
        [ [ displayEntryIn (bookLedger state) (ledgerEntry r)
          , T.show (ledgerDate r)
          , T.concat [ledgerAccountCode r, nameSeparator, ledgerAccountName r]
          , joinedText (ledgerCounterAccounts r)
          , ledgerDescription r
          , orNone lang id (ledgerCounterparty r)
          , groupDigits (ledgerDebit r)
          , groupDigits (ledgerCredit r)
          , groupDigits (ledgerRunningBalance r)
          ]
        | r <- rows
        ]
