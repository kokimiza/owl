{- | プレゼンター：後発事象の日付の関係（FR-RPT-027、設計書 6.17.9）。
承認した報告版の一覧は、承認を記録した時点の帳簿の内容で示す（@projection@ も、その時点のものを渡す）。
日付の関係だけを示し、報告を修正すべき事象かどうかは分類しない。そのことを必ず添える。
-}
module Interface.Presenter.Reporting.Subsequent
    ( presentSubsequentEvents
    , presentSubsequentError
    )
where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayFactIn, displayReportIn)
import Domain.Book (BookState, bookFacts, bookReports)
import Domain.Fact (KnownOn (..))
import Domain.Reporting (ReportId, finalizedEdition, findReport, reportTitle)
import Domain.Shared.Id (displayId)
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
        <> [say (AsApprovedNote (displayId tx)) | tx <- toList (knownThrough view)]
        <> ( case subsequent view of
                [] -> [say NoEvents]
                events ->
                    renderTable
                        (map say [EventColumn, RelationColumn, DateColumn, LabelColumn, AmountColumn, StatusColumn])
                        (map row events)
           )
        <> [say SinceHeading | not (null (sinceApproval view))]
        <> map (say . since) (sinceApproval view)
        <> [say NotClassifiedNote]
    where
        say = subsequentText lang
        from = T.show (balanceSheetDate view)
        title = foldMap (reportTitle . finalizedEdition) (findReport i (bookReports state))
        shown = displayFactIn (bookFacts state)
        row event = let (fact, relation, day) = related event in cells fact relation day
        related = \case
            OccurredAfter fact day -> (fact, OccurredWord, day)
            KnownAfter fact (Declared day) -> (fact, KnownWord, day)
            KnownAfter fact (DefaultedToRecordedDay day) -> (fact, KnownDefaultWord, day)
        since = \case
            MovedSince fact old new -> MovedLine (shown fact) (T.show new) (T.show old)
            RetractedSince fact -> RetractedLine (shown fact)
            RevisedSince fact -> RevisedLine (shown fact)
            FoundSince event -> let (fact, relation, day) = related event in FoundLine (T.show day) (shown fact) (say relation)
        cells fact relation day =
            let
                found = nodeSummary projection (EntityNode (RefFact fact))
                orNone f = maybe (say NoValue) f found
            in
                [ shown fact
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
        ApprovalNotReproduced i -> NotReproduced (shown i)
    where
        shown = displayReportIn (bookReports state)
