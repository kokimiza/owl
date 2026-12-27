-- | 照合の結果の計算（残高・差・説明の付かない額・明細のない期間）。
module Domain.Reconciliation.Result
    ( calculateResult
    , uncovered
    )
where

import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (addDays)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Reconciliation.Context
import Domain.Reconciliation.Pair
import Domain.Reconciliation.Record
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Money (Currency (JPY), Money (..))

import Domain.Ledger.Journal qualified as Journal


calculateResult :: ReconciliationContext -> Reconciliation -> RecResult
calculateResult context rec =
    RecResult
        balance
        statement
        delta
        unpairedObs
        unpairedLines
        (fmap (\value -> value {minor = minor value - explained}) delta)
        gaps
    where
        known = observationsFor context rec
        linesInPeriod = linesFor (reconciliationLedger context) rec
        openObservations = Map.withoutKeys known (Set.fromList (map pairObservation (reconciliationPairs rec)))
        openLines = Map.withoutKeys linesInPeriod (Set.fromList (map pairLine (reconciliationPairs rec)))
        unpairedObs = Map.keys openObservations
        unpairedLines = Map.keys openLines
        autoBalance = case Set.toList
            ( Set.fromList
                [ value
                | StatementObservation _ date _ (Just value) _ <- Map.elems known
                , date == rangeEnd (recCoverage rec)
                ]
            ) of
            [n] -> Just n
            _ -> Nothing
        (asOf, statement) = case recManualBalance rec of
            Just (ManualBalance date value _) -> (date, Just value)
            Nothing -> (rangeEnd (recCoverage rec), autoBalance)
        balance =
            Money
                JPY
                ( sum
                    [ minor (signedLine rec line)
                    | entry <- Journal.findPostedEntries (reconciliationLedger context)
                    , Journal.accountingDate entry <= asOf
                    , line <- Journal.journalLines entry
                    , Journal.lineAccount line == recAccount rec
                    ]
                )
        delta = (\external -> external {minor = minor external - minor balance}) <$> statement
        explained = sum (mapMaybe justificationEffect (reconciliationJustifications rec))
        justificationEffect justification = case justificationTarget justification of
            Left i
                | Just (StatementObservation _ date amount _ _) <- Map.lookup i openObservations
                , date <= asOf ->
                    Just (minor amount)
            Right i
                | Just (entry, line) <- Map.lookup i openLines
                , Journal.accountingDate entry <= asOf ->
                    Just (negate (minor (signedLine rec line)))
            _ -> Nothing
        gaps =
            uncovered
                (recCoverage rec)
                [ range
                | i <- recSources rec
                , Just (StatementSource _ (Just range) _) <- [findStatementSource context i]
                ]


uncovered :: DateRange -> [DateRange] -> [DateRange]
uncovered coverage sources = go (rangeStart coverage) (sort sources)
    where
        end = rangeEnd coverage
        go start _ | start > end = []
        go start [] = maybe [] pure (mkDateRange start end)
        go start (source : rest)
            | rangeEnd source < start = go start rest
            | otherwise =
                maybe [] pure (mkDateRange start (min end (addDays (-1) (rangeStart source))))
                    <> go (addDays 1 (rangeEnd source)) rest
