-- | 未消込・明細の照合・未確定の事項
module Interface.Presenter.Book.Listing.Pending
    ( presentOpenItems
    , presentObservations
    , presentMatches
    , presentReview
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Traceability.Explain
import Query.FinancialView
import Query.RecordSearch (ReviewReason (..))
import Query.Traceability

import Domain.Ingestion qualified as Ingestion


-- 未消込・照合・未確定 -------------------------------------------------------

presentOpenItems :: Language -> BookState -> Day -> [ClearingRow] -> [Text]
presentOpenItems lang state asOf rows =
    say lang (AsOfNote (T.show asOf))
        : table
            lang
            [ IdColumn
            , DateColumn
            , AccountColumn
            , CounterpartyColumn
            , LabelColumn
            , OriginalColumn
            , SettledColumn
            , RemainingColumn
            , DueColumn
            , OverdueColumn
            ]
            [ [ displayLineIn (bookLedger state) (clearingLine r)
              , T.show (clearingDate r)
              , T.concat [clearingAccountCode r, nameSeparator, clearingAccountName r]
              , orNone lang id (clearingCounterparty r)
              , clearingDescription r
              , groupDigits (clearingOriginal r)
              , groupDigits (clearingOriginal r - clearingRemaining r)
              , groupDigits (clearingRemaining r)
              , orNone lang T.show (clearingDueDate r)
              , if clearingOverdue r then say lang YesValue else say lang NoValue
              ]
            | r <- rows
            ]


presentObservations :: Language -> BookState -> [Ingestion.Observation] -> [Text]
presentObservations lang state observations =
    table
        lang
        [IdColumn, DateColumn, LabelColumn, CounterpartyColumn, AmountColumn, StatusColumn]
        [ [ displayObservationIn (bookIngestion state) (Ingestion.observationId o)
          , T.show (Ingestion.rowDate row)
          , Ingestion.rowDescription row
          , orNone lang id (Ingestion.rowCounterparty row)
          , yen (Ingestion.rowAmount row)
          , say lang case Ingestion.observationResolution o of
                Ingestion.Unresolved -> UnresolvedStatus
                Ingestion.Duplicate _ _ -> DuplicateStatus
                Ingestion.Identified {} -> IdentifiedStatus
                Ingestion.Ignored _ -> IgnoredStatus
          ]
        | o <- observations
        , let
            row = Ingestion.observationNormalized o
        ]


presentMatches :: Language -> BookState -> [Ingestion.MatchCandidate] -> [Text]
presentMatches lang state candidates =
    table
        lang
        [IdColumn, MatchColumn]
        [ [displayNode state (EntityNode ref), joinedText (map reasonOf reasons)]
        | Ingestion.MatchCandidate ref reasons <- candidates
        ]
        <> [say lang FactMatchHint | any isFact candidates]
        <> [say lang ObservationMatchHint | not (all isFact candidates)]
    where
        isFact = \case
            Ingestion.MatchCandidate (RefFact _) _ -> True
            _ -> False
        reasonOf = \case
            Ingestion.AmountEqual -> say lang MatchAmount
            Ingestion.DateWithin days -> say lang (MatchDate (fromInteger days))
            Ingestion.ReferenceEqual ref -> say lang (MatchReference ref)
            Ingestion.CounterpartySimilar _ -> say lang MatchCounterparty
            Ingestion.DescriptionSimilar _ -> say lang MatchDescription


-- | 未確定の事項と、それぞれを確定する次のコマンド（FR-DEC-007）。
presentReview :: Language -> BookState -> [(ReviewReason, NodeSummary)] -> [Text]
presentReview lang state rows = case rows of
    [] -> [say lang NothingToReview]
    _ ->
        table
            lang
            [StatusColumn, IdColumn, DateColumn, LabelColumn, AmountColumn, CommandColumn]
            [ [ say lang case reason of
                    DraftFactReason -> ReviewDraftFact
                    ProposedDecisionReason -> ReviewProposedDecision
                    ProposedAssessmentReason -> ReviewProposedAssessment
                    StaleDecisionReason -> ReviewStaleDecision
                    StaleAssessmentReason -> ReviewStaleAssessment
                    DraftJournalReason -> ReviewDraftJournal
              , shown
              , orNone lang T.show (summaryDate s)
              , labelText lang (summaryLabel s)
              , orNone lang yen (summaryAmount s)
              , reviewCommand reason shown
              ]
            | (reason, s) <- rows
            , let
                shown = displayNode state (summaryRef s)
            ]
