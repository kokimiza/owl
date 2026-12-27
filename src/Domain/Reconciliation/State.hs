-- | 照合の集約の状態・イベントと、その中の検索。
module Domain.Reconciliation.State
    ( ReconciliationState (..)
    , emptyReconciliations
    , findReconciliation
    , allReconciliations
    , activeConfirmations
    , staleReconciliations
    , ReconciliationEvent (..)
    , reservedPairs
    , withoutPair
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Ingestion (ObservationId)
import Domain.Ledger.Journal (LedgerState)
import Domain.Reconciliation.Context
import Domain.Reconciliation.Pair
import Domain.Reconciliation.Record
import Domain.Shared.Actor (Actor)
import Domain.Shared.Reason (Reason)


newtype ReconciliationState = ReconciliationState (Map ReconciliationId Reconciliation)
    deriving stock (Data, Eq, Generic, Show)


emptyReconciliations :: ReconciliationState
emptyReconciliations = ReconciliationState Map.empty


findReconciliation :: ReconciliationId -> ReconciliationState -> Maybe Reconciliation
findReconciliation i (ReconciliationState reconciliations) = Map.lookup i reconciliations


-- | 置き換えられた照合も含むすべての照合。
allReconciliations :: ReconciliationState -> [Reconciliation]
allReconciliations (ReconciliationState reconciliations) = Map.elems reconciliations


activeConfirmations :: ReconciliationState -> [Reconciliation]
activeConfirmations (ReconciliationState reconciliations) =
    [rec | rec <- Map.elems reconciliations, ReconciliationConfirmedStatus _ _ <- [recStatus rec]]


staleReconciliations :: LedgerState -> ReconciliationState -> [ReconciliationId]
staleReconciliations ledger (ReconciliationState reconciliations) =
    [ recId rec
    | rec <- Map.elems reconciliations
    , ReconciliationConfirmedStatus _ result <- [recStatus rec]
    , Map.keysSet (linesFor ledger rec)
        /= Set.fromList (map pairLine (reconciliationPairs rec) <> unmatchedLines result)
    ]


data ReconciliationEvent
    = ReconciliationStarted Reconciliation
    | ItemsPaired ReconciliationId Pair
    | ItemsUnpaired ReconciliationId ObservationId Reason
    | DifferenceJustified ReconciliationId Justification
    | ReconciliationConfirmed ReconciliationId Actor RecResult
    deriving stock (Data, Eq, Generic, Show)


-- | その組が付いていない状態。
withoutPair :: ReconciliationId -> Pair -> ReconciliationState -> ReconciliationState
withoutPair i pair (ReconciliationState reconciliations) =
    ReconciliationState
        ( Map.adjust
            (\rec -> rec {recPairs = Map.delete (pairObservation pair) (recPairs rec)})
            i
            reconciliations
        )


reservedPairs :: Reconciliation -> ReconciliationState -> [Pair]
reservedPairs rec (ReconciliationState reconciliations) =
    [ pair
    | other <- Map.elems reconciliations
    , Just (recId other) /= recReplaces rec
    , case recStatus other of ReconciliationSupersededStatus {} -> False; _ -> True
    , pair <- reconciliationPairs other
    ]


applyEvent :: ReconciliationState -> ReconciliationEvent -> ReconciliationState
applyEvent (ReconciliationState reconciliations) event = ReconciliationState $ case event of
    ReconciliationStarted rec -> Map.insert (recId rec) rec reconciliations
    ItemsPaired i pair ->
        change
            i
            (\rec -> rec {recPairs = Map.insertWith unitePairs (pairObservation pair) pair (recPairs rec)})
    ItemsUnpaired i obs _ -> change i (\rec -> rec {recPairs = Map.delete obs (recPairs rec)})
    DifferenceJustified i justification ->
        change
            i
            ( \rec ->
                rec {
                    recJustifications =
                        Map.insert (justificationTarget justification) justification (recJustifications rec)
                    }
            )
    ReconciliationConfirmed i actor result ->
        let
            finalized = change i (\rec -> rec {recStatus = ReconciliationConfirmedStatus actor result})
        in
            case Map.lookup i reconciliations >>= recReplaces of
                Nothing -> finalized
                Just old -> Map.adjust (supersede i) old finalized
    where
        change i f = Map.adjust f i reconciliations
        supersede i rec = case recStatus rec of
            ReconciliationConfirmedStatus actor result -> rec {recStatus = ReconciliationSupersededStatus i actor result}
            _ -> rec
