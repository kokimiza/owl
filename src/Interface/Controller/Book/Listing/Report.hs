-- | 残高・未消込・財務諸表・報告版の照会（設計書 11.2、11.4）。
module Interface.Controller.Book.Listing.Report
    ( accountBalance
    , openItems
    , statement
    , lineageOf
    , subsequentTo
    )
where

import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Reporting (ReportBasis (..), ReportKind (..), ReportRange (..))
import Domain.Shared.DateRange (mkDateRange, rangeEnd, rangeStart)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Cli.Listing
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Book.Listing
import Interface.Presenter.Reporting.Lineage (presentReportLineage)
import Interface.Presenter.Reporting.Subsequent (presentSubsequentError, presentSubsequentEvents)
import Interface.Presenter.Traceability.Explain
import Query.Explanation (explainBalance)
import Query.FinancialView
import Query.History (RecordedAt (..), historyAt)
import Query.ReportBreakdowns (reportBreakdowns)
import Query.ReportLineageView (reportLineageView)
import Query.StatementTable (statementTable)
import Query.SubsequentEventView (SubsequentEventView (knownThrough), subsequentEvents)
import Query.Traceability

import Query.SubaccountBalanceView qualified as Split


-- | 科目の残高と根拠、または補助科目ごとの残高。
accountBalance :: Inquiry -> Text -> Maybe Day -> SubaccountScope -> Either [Text] [Text]
accountBalance inquiry wanted asOf scope = do
    i <- accountNamed inquiry wanted
    let
        day = fromMaybe (inquiryDay inquiry) asOf
        split = Split.subaccountBalanceView (bookChart state) (bookLedger state) i day
    case scope of
        EachSubaccount -> Right (presentSubaccountBalances lang state split)
        OneSubaccount raw -> do
            sub <- named inquiry (resolveSubaccountAny state i raw)
            Right $
                presentSubaccountBalances
                    lang
                    state
                    (Split.onlySubaccount sub split)
        WholeAccount -> do
            p <- projectionOf inquiry
            presentBalanceExplanation lang state <$> traced inquiry (explainBalance p i (Just (AsOfDay day)))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 未消込の残高。
openItems :: Inquiry -> ItemQuery -> Either [Text] [Text]
openItems inquiry query = do
    past <- recorded inquiry (itemsAt query)
    accountId <- traverse (accountNamed inquiry) (itemsAccount query)
    counterparty <-
        traverse (counterpartyNamed inquiry) (itemsCounterparty query)
    let
        asOf = fromMaybe (inquiryDay inquiry) (itemsAsOf query)
        rows = (if itemsAll query then openItemRows else clearingRows) asOf past
    Right $
        presentOpenItems
            lang
            past
            asOf
            [ r
            | r <- rows
            , maybe True (== clearingAccountId r) accountId
            , maybe True ((== clearingCounterpartyId r) . Just) counterparty
            , clearingOverdue r || not (itemsOverdue query)
            ]
    where
        lang = inquiryLanguage inquiry


-- | 財務諸表・試算表・仕訳帳・元帳。
statement :: Inquiry -> StatementQuery -> Either [Text] [Text]
statement inquiry query = do
    past <- recorded inquiry (statementAt query)
    chosen <- traverse (periodNamed inquiry) (statementPeriod query)
    accountId <- traverse (accountNamed inquiry) (statementAccount query)
    let
        from = maybe (statementFrom query) (Just . rangeStart) chosen
        to = fromMaybe (inquiryDay inquiry) (maybe (statementTo query) (Just . rangeEnd) chosen)
        drafts = statementDrafts query
    range <-
        maybe
            (failing inquiry BadReportRange)
            Right
            (mkDateRange (fromMaybe (min to (fromGregorian 1 1 1)) from) to)
    let
        scope = case from of
            Just start -> [listingText lang (RangeNote (T.show start) (T.show to))]
            Nothing -> [listingText lang (AsOfNote (T.show to))]
        basis = if drafts then IncludingDrafts else PostedOnly
        asOf = AsOfDay to
        table kind span' =
            first
                (const [listingText lang BadReportRange])
                ( presentStatement lang kind scope drafts
                    <$> statementTable kind span' basis past
                )
    case statementKind query of
        BalanceSheetTable -> table BalanceSheet asOf
        TrialBalanceTable -> table TrialBalance (maybe asOf (const (During range)) from)
        -- 損益は期間の表なので、始まりがなければ選べない
        IncomeStatementTable
            | isNothing from -> failing inquiry BadReportRange
            | otherwise -> table IncomeStatement (During range)
        JournalTable ->
            Right $
                scope
                    <> presentJournalTable
                        lang
                        past
                        (journalBookIn range basis past)
        LedgerTable ->
            Right $
                scope
                    <> presentLedgerTable
                        lang
                        past
                        (foldMap (\i -> accountLedgerIn range i past) accountId)
    where
        lang = inquiryLanguage inquiry


-- | 報告版の系譜（FR-RPT-026）。
lineageOf :: Inquiry -> Text -> Either [Text] [Text]
lineageOf inquiry wanted = do
    i <- named inquiry (resolveReport (bookReports state) wanted)
    Right
        (foldMap (presentReportLineage lang state) (reportLineageView breakdowns i (bookReports state)))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry
        breakdowns = reportBreakdowns (openedTxHistory (inquiryBook inquiry))


-- | 報告版の決算日の後の事実（FR-RPT-027）。
subsequentTo :: Inquiry -> Text -> Either [Text] [Text]
subsequentTo inquiry wanted = do
    i <- named inquiry (resolveReport (bookReports state) wanted)
    view <-
        first (pure . presentSubsequentError lang state) (subsequentEvents (openedTxHistory book) i state)
    -- 一覧の内容も、一覧を作った時点のものを示す
    let
        asApproved = maybe Right (historyAt . AtTransaction) (knownThrough view) (openedTxHistory book)
    p <-
        either
            (const (projectionOf inquiry))
            (first (pure . presentTraceError lang state) . projectTrace)
            asApproved
    Right (presentSubsequentEvents lang state p i view)
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry
