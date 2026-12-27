-- | 照合の開始と組の検証。
module Domain.Reconciliation.Rules
    ( startReconciliation
    , validateReplacement
    , validatePair
    , validateFreePair
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (isJust)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId)
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Reconciliation.Context
import Domain.Reconciliation.Pair
import Domain.Reconciliation.Record
import Domain.Reconciliation.State
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id
import Domain.Shared.Validation


startReconciliation
    :: ReconciliationContext
    -> ReconciliationState
    -> ReconciliationId
    -> AccountId
    -> [ImportId]
    -> DateRange
    -> Maybe ManualBalance
    -> Maybe ReconciliationId
    -> Validation [ReconciliationError] ReconciliationEvent
startReconciliation context state i account sources coverage balance replaces =
    ( \side ->
        ReconciliationStarted
            ( Reconciliation
                i
                account
                side
                uniqueSources
                coverage
                balance
                replaces
                Map.empty
                Map.empty
                ReconciliationDraft
            )
    )
        <$> ( maybe (failure [AccountNotReconcilable account]) ok (reconciliationAccountSide context account)
                <* check (not (isJust (findReconciliation i state))) (DuplicateReconciliationId i)
                <* traverse_ validateSource uniqueSources
                <* maybe (ok ()) validateBalance balance
                <* validateReplacement state account coverage replaces
            )
    where
        uniqueSources = Set.toList (Set.fromList sources)
        validateSource source = case findStatementSource context source of
            Nothing -> failure [SourceNotFound source]
            Just (StatementSource actual _ _) -> check (actual == account) (SourceAccountMismatch source)
        validateBalance (ManualBalance date _ evidence) =
            check (containsDay coverage date) (StatementBalanceOutsideCoverage date)
                *> check (statementEvidenceExists context evidence) (StatementEvidenceUnavailable evidence)


validateReplacement
    :: ReconciliationState
    -> AccountId
    -> DateRange
    -> Maybe ReconciliationId
    -> Validation [ReconciliationError] ()
validateReplacement state account coverage = maybe (ok ()) $ \old ->
    check
        ( case findReconciliation old state of
            Just rec
                | ReconciliationConfirmedStatus _ _ <- recStatus rec ->
                    recAccount rec == account && recCoverage rec == coverage
            _ -> False
        )
        (InvalidReconciliationReplacement old)


validatePair
    :: ReconciliationContext
    -> Reconciliation
    -> ObservationId
    -> LineId
    -> Validation [ReconciliationError] ()
validatePair context rec obs line =
    check (Map.member obs (observationsFor context rec)) (ObservationOutsideReconciliation obs)
        *> check
            (Map.member line (linesFor (reconciliationLedger context) rec))
            (LineOutsideReconciliation line)


validateFreePair :: [Pair] -> ObservationId -> LineId -> Validation [ReconciliationError] ()
validateFreePair pairs obs line =
    check (not (any ((== obs) . pairObservation) pairs)) (ObservationAlreadyPaired obs)
        *> check (not (any ((== line) . pairLine) pairs)) (LineAlreadyPaired line)
