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
    , unitePairs
    , isSamePair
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


-- | 組の根拠。同じ組が並行して違う根拠で付けば、順の小さい方を残す。たどれる根拠を、手で付けた理由より先に置く。
data PairBasis = ViaTrace FactId DecisionId | ManuallyPaired Reason
    deriving stock (Data, Eq, Generic, Ord, Show)


data Pair = Pair ObservationId LineId PairBasis deriving stock (Data, Eq, Generic, Show)


data TraceCandidate = TraceCandidate ObservationId LineId FactId DecisionId
    deriving stock (Data, Eq, Generic, Show)


-- | 並行して付いた、同じ組を一つにまとめる。
unitePairs :: Pair -> Pair -> Pair
unitePairs (Pair observation line a) (Pair _ _ b) = Pair observation line (min a b)


-- | 根拠を問わず、同じ組か。
isSamePair :: Pair -> Pair -> Bool
isSamePair a b = pairObservation a == pairObservation b && pairLine a == pairLine b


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
