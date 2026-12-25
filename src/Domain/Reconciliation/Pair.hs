-- | 照合の組と、差の理由（値オブジェクト）。
module Domain.Reconciliation.Pair
    ( PairChoice (..)
    , PairBasis (..)
    , Pair (..)
    , TraceCandidate (..)
    , DifferenceKind (..)
    , Justification (..)
    , pairObservation
    , pairLine
    , pairBasis
    , justificationTarget
    , justificationKind
    , justificationReason
    , pairHas
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Decision (DecisionId)
import Domain.Fact (FactId)
import Domain.Ingestion (ObservationId)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)


data PairChoice = UseTrace | ManualPair Reason deriving stock (Data, Eq, Generic, Show)


data PairBasis = ViaTrace FactId DecisionId | ManuallyPaired Reason
    deriving stock (Data, Eq, Generic, Show)


data Pair = Pair ObservationId LineId PairBasis deriving stock (Data, Eq, Generic, Show)


data TraceCandidate = TraceCandidate ObservationId LineId FactId DecisionId
    deriving stock (Data, Eq, Generic, Show)


data DifferenceKind = TimingDifference | ExternalError | OtherDifference
    deriving stock (Data, Eq, Generic, Show)


data Justification = Justification (Either ObservationId LineId) DifferenceKind Reason
    deriving stock (Data, Eq, Generic, Show)


pairObservation :: Pair -> ObservationId
pairObservation (Pair observation _ _) = observation


pairLine :: Pair -> LineId
pairLine (Pair _ line _) = line


pairBasis :: Pair -> PairBasis
pairBasis (Pair _ _ basis) = basis


justificationTarget :: Justification -> Either ObservationId LineId
justificationTarget (Justification target _ _) = target


justificationKind :: Justification -> DifferenceKind
justificationKind (Justification _ kind _) = kind


justificationReason :: Justification -> Reason
justificationReason (Justification _ _ reason) = reason


pairHas :: Either ObservationId LineId -> Pair -> Bool
pairHas target pair = either (== pairObservation pair) (== pairLine pair) target
