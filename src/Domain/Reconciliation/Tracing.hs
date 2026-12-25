-- | 観測から事実・判断・仕訳をたどった、組の候補。
module Domain.Reconciliation.Tracing
    ( proposeTracePairs
    , traceCandidates
    )
where

import Data.Foldable (toList)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Ingestion (ObservationId)
import Domain.Reconciliation.Context
import Domain.Reconciliation.Pair
import Domain.Reconciliation.Record
import Domain.Reconciliation.State

import Domain.Ledger.Journal qualified as Journal


proposeTracePairs
    :: ReconciliationContext -> ReconciliationId -> ReconciliationState -> [TraceCandidate]
proposeTracePairs context i state = case findReconciliation i state of
    Just rec
        | recStatus rec == ReconciliationDraft -> uniquePairs rec
    _ -> []
    where
        uniquePairs rec =
            [candidate | (line, candidate) <- candidates, Map.lookup line occurrences == Just (1 :: Int)]
            where
                reserved = reservedPairs rec state
                takenObservations = Set.fromList (map pairObservation reserved)
                takenLines = Set.fromList (map pairLine reserved)
                matchesFor = traceCandidates context rec
                candidates =
                    [ (line, candidate)
                    | observation <- Map.keys (observationsFor context rec)
                    , Set.notMember observation takenObservations
                    , [candidate@(TraceCandidate _ line _ _)] <- [matchesFor observation]
                    , Set.notMember line takenLines
                    ]
                occurrences = Map.fromListWith (+) [(line, 1) | (line, _) <- candidates]


traceCandidates :: ReconciliationContext -> Reconciliation -> ObservationId -> [TraceCandidate]
traceCandidates context rec = \obs ->
    [ TraceCandidate obs lineId fact decision
    | Just (StatementObservation _ _ amount _ (Just fact)) <-
        [Map.lookup obs observations]
    , (lineId, (entry, line)) <- linesInPeriod
    , signedLine rec line == amount
    , Journal.FromDecisions provenance <- [Journal.origin entry]
    , decision <- toList provenance
    , Set.member decision (traceDecisions context fact)
    ]
    where
        observations = observationsFor context rec
        linesInPeriod = Map.toList (linesFor (reconciliationLedger context) rec)
