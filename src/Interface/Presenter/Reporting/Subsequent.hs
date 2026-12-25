{- | プレゼンター：後発事象の日付の関係（FR-RPT-027、設計書 6.17.9）。
日付の関係だけを示し、報告を修正すべき事象かどうかは分類しない。そのことを必ず添える。
-}
module Interface.Presenter.Reporting.Subsequent
    ( presentSubsequentEvents
    , presentSubsequentError
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayFactIn, displayReportIn)
import Domain.Book (BookState, bookFacts, bookReports)
import Domain.Fact (KnownOn (..))
import Domain.Reporting (ReportId, finalizedEdition, findReport, reportTitle)
import Domain.Shared.Money (minor)
import Domain.Shared.Ref (EntityRef (RefFact))
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Reporting.Subsequent
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain (labelText, statusWord)
import Query.SubsequentEventView
import Query.Traceability (NodeRef (EntityNode), NodeSummary (..), TraceProjection, nodeSummary)


presentSubsequentEvents
    :: Language -> BookState -> TraceProjection -> ReportId -> SubsequentEventView -> [Text]
presentSubsequentEvents lang state projection i view =
    [ say (SubsequentHeading (displayReportIn (bookReports state) i) title)
    , say (maybe (OpenRange from) (ApprovedRange from . T.show) (approvedOn view))
    ]
        <> ( case subsequent view of
                [] -> [say NoEvents]
                events ->
                    renderTable
                        (map say [EventColumn, RelationColumn, DateColumn, LabelColumn, AmountColumn, StatusColumn])
                        (map row events)
           )
        <> [say NotClassifiedNote]
    where
        say = subsequentText lang
        from = T.show (balanceSheetDate view)
        title = foldMap (reportTitle . finalizedEdition) (findReport i (bookReports state))
        row = \case
            OccurredAfter fact day -> cells fact OccurredWord day
            KnownAfter fact (Declared day) -> cells fact KnownWord day
            KnownAfter fact (DefaultedToRecordedDay day) -> cells fact KnownDefaultWord day
        cells fact relation day =
            let
                found = nodeSummary projection (EntityNode (RefFact fact))
                orNone f = maybe (say NoValue) f found
            in
                [ displayFactIn (bookFacts state) fact
                , say relation
                , T.show day
                , orNone (labelText lang . summaryLabel)
                , maybe (say NoValue) (groupDigits . minor) (summaryAmount =<< found)
                , orNone (statusWord lang . summaryStatus)
                ]


presentSubsequentError :: Language -> BookState -> SubsequentEventError -> Text
presentSubsequentError lang state =
    subsequentText lang . \case
        ReportNotFound i -> MissingReport (shown i)
        NotABalanceSheet i -> NotBalanceSheet (shown i)
    where
        shown = displayReportIn (bookReports state)
