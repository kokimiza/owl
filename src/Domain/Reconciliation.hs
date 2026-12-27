-- | 外部資料と元帳の照合（設計書 6.10）。
module Domain.Reconciliation
    ( ReconciliationId
    , StatementObservation (..)
    , StatementSource (..)
    , ManualBalance (..)
    , PairChoice (..)
    , PairBasis (..)
    , Pair
    , pairObservation
    , pairLine
    , pairBasis
    , isSamePair
    , unitePairs
    , TraceCandidate (..)
    , DifferenceKind (..)
    , Justification
    , justificationTarget
    , justificationKind
    , justificationReason
    , RecResult (..)
    , ReconciliationStatus (..)
    , Reconciliation
    , reconciliationId
    , reconciliationAccount
    , reconciliationCoverage
    , reconciliationStatus
    , reconciliationPairs
    , reconciliationSources
    , reconciliationJustifications
    , ReconciliationState
    , emptyReconciliations
    , findReconciliation
    , allReconciliations
    , proposeTracePairs
    , staleReconciliations
    , activeConfirmations
    , uncovered
    , withoutPair
    , ReconciliationContext (..)
    , ReconciliationCommand (..)
    , ReconciliationEvent (..)
    , ReconciliationError (..)
    , decide
    , commandOf
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId)
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Reconciliation.Context
import Domain.Reconciliation.Pair
import Domain.Reconciliation.Record
import Domain.Reconciliation.Result
import Domain.Reconciliation.Rules
import Domain.Reconciliation.State
import Domain.Reconciliation.Tracing
import Domain.Shared.Actor (Actor)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


data ReconciliationCommand
    = StartReconciliation
        ReconciliationId
        AccountId
        [ImportId]
        DateRange
        (Maybe ManualBalance)
        (Maybe ReconciliationId)
    | PairItems ReconciliationId ObservationId LineId PairChoice
    | UnpairItems ReconciliationId ObservationId Reason
    | JustifyDifference ReconciliationId (Either ObservationId LineId) DifferenceKind Reason
    | ConfirmReconciliation ReconciliationId Actor
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ReconciliationContext
    -> ReconciliationCommand
    -> ReconciliationState
    -> Either [ReconciliationError] [ReconciliationEvent]
decide context command state = fmap (: []) $ case command of
    StartReconciliation i account sources coverage balance replaces ->
        toEither (startReconciliation context state i account sources coverage balance replaces)
    PairItems i obs line choice -> withDraft i $ \rec -> do
        _ <-
            toEither (validatePair context rec obs line *> validateFreePair (reservedPairs rec state) obs line)
        basis <- case choice of
            ManualPair reason -> Right (ManuallyPaired reason)
            UseTrace -> case traceCandidates context rec obs of
                [TraceCandidate _ candidate fact decision] | candidate == line -> Right (ViaTrace fact decision)
                _ -> Left [TraceNotUnique obs]
        pure (ItemsPaired i (Pair obs line basis))
    UnpairItems i obs reason -> withDraft i $ \rec ->
        toEither
            ( ItemsUnpaired i obs reason
                <$ check (Map.member obs (recPairs rec)) (ObservationNotPaired obs)
            )
    JustifyDifference i target kind reason -> withDraft i $ \rec ->
        toEither
            ( DifferenceJustified i (Justification target kind reason)
                <$ ( validateDifference rec target
                        *> check (not (any (pairHas target) (recPairs rec))) (DifferenceAlreadyPaired target)
                        *> check
                            (Map.notMember target (recJustifications rec))
                            (DifferenceAlreadyJustified target)
                   )
            )
    ConfirmReconciliation i actor -> withDraft i $ \rec ->
        toEither
            ( ReconciliationConfirmed i actor (calculateResult context rec)
                <$ ( validateReplacement state (recAccount rec) (recCoverage rec) (recReplaces rec)
                        *> traverse_ (\pair -> validatePair context rec (pairObservation pair) (pairLine pair)) (recPairs rec)
                   )
            )
    where
        withDraft i f = case findReconciliation i state of
            Nothing -> Left [ReconciliationNotFound i]
            Just rec | recStatus rec == ReconciliationDraft -> f rec
            Just _ -> Left [ReconciliationNotDraft i]
        validateDifference rec =
            either
                (\obs -> check (Map.member obs (observationsFor context rec)) (ObservationOutsideReconciliation obs))
                ( \line ->
                    check
                        (Map.member line (linesFor (reconciliationLedger context) rec))
                        (LineOutsideReconciliation line)
                )


-- | 記録からもとの操作を組み立てる。
commandOf :: ReconciliationEvent -> ReconciliationCommand
commandOf = \case
    ReconciliationStarted rec ->
        StartReconciliation
            (recId rec)
            (recAccount rec)
            (recSources rec)
            (recCoverage rec)
            (recManualBalance rec)
            (recReplaces rec)
    ItemsPaired i pair -> PairItems i (pairObservation pair) (pairLine pair) case pairBasis pair of
        ViaTrace _ _ -> UseTrace
        ManuallyPaired reason -> ManualPair reason
    ItemsUnpaired i obs reason -> UnpairItems i obs reason
    DifferenceJustified i difference ->
        JustifyDifference
            i
            (justificationTarget difference)
            (justificationKind difference)
            (justificationReason difference)
    ReconciliationConfirmed i actor _ -> ConfirmReconciliation i actor
