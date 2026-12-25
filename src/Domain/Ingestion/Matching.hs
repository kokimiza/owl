{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 観測に当たりそうな記録の候補と、その理由。
module Domain.Ingestion.Matching
    ( MatchReason (..)
    , MatchCandidate (..)
    , matchCandidates
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Calendar (diffDays)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Fact (FactId)
import Domain.Ingestion.Batch
import Domain.Ingestion.Observation
import Domain.Ingestion.Row
import Domain.Ingestion.State
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Fact qualified as Fact


data MatchReason
    = AmountEqual
    | DateWithin Integer
    | ReferenceEqual Text
    | CounterpartySimilar [Text]
    | DescriptionSimilar [Text]
    deriving stock (Data, Eq, Generic, Show)


data MatchCandidate = MatchCandidate EntityRef [MatchReason]
    deriving stock (Data, Eq, Generic, Show)


-- | 観測の照合候補。事実の取引先は、引数で渡す名称（取引先マスタの現在の名称）で明細の取引先と比べる。
matchCandidates
    :: (CounterpartyId -> Maybe Text)
    -> ObservationId
    -> [(FactId, Fact.FactContent)]
    -> IngestionState
    -> [MatchCandidate]
matchCandidates counterpartyName i facts state@(IngestionState _ batches observations)
    | Just observation <- findObservation i state
    , observation.resolution == Unresolved =
        sortOn rank $
            [ MatchCandidate (RefFact fact) reasons
            | (fact, content) <- facts
            , Set.notMember fact observation.rejectedFacts
            , let
                reasons = matchFacts observation.normalizedRow content
            , worthConsidering reasons
            ]
                <> [ MatchCandidate (RefObservation (observationId other)) reasons
                   | other <- Map.elems observations
                   , other.sourceBatch /= observation.sourceBatch
                   , other.resolution == Unresolved
                   , fmap batchAccount (Map.lookup other.sourceBatch batches)
                        == fmap batchAccount (Map.lookup observation.sourceBatch batches)
                   , let
                        reasons = matchRows observation.normalizedRow other.normalizedRow
                   , worthConsidering reasons
                   ]
    | otherwise = []
    where
        rank (MatchCandidate target reasons) = (Down (sum (map score reasons)), target)
        score :: MatchReason -> Int
        score = \case
            (AmountEqual; ReferenceEqual _) -> 5
            DateWithin _ -> 3
            CounterpartySimilar _ -> 2
            DescriptionSimilar _ -> 1
        worthConsidering reasons = AmountEqual `elem` reasons && length reasons > 1 || any isReference reasons
        isReference (ReferenceEqual _) = True
        isReference _ = False
        matchFacts row fact =
            [ AmountEqual
            | currency (rowAmount row) == currency (Fact.amount fact)
            , abs (minor (rowAmount row)) == abs (minor (Fact.amount fact))
            ]
                <> dateReason (rowDate row) (Fact.occurredOn (Fact.dates fact))
                <> [ReferenceEqual ref | Just ref <- [rowReference row], Fact.contract fact == Just ref]
                <> commonText CounterpartySimilar (rowCounterparty row) (Fact.counterparty fact >>= counterpartyName)
                <> commonText DescriptionSimilar (Just (rowDescription row)) (Just (Fact.description fact))
        matchRows a b =
            [AmountEqual | rowAmount a == rowAmount b]
                <> dateReason (rowDate a) (rowDate b)
                <> [ReferenceEqual ref | Just ref <- [rowReference a], rowReference b == Just ref]
                <> commonText CounterpartySimilar (rowCounterparty a) (rowCounterparty b)
                <> commonText DescriptionSimilar (Just (rowDescription a)) (Just (rowDescription b))
        dateReason a b = let days = abs (diffDays a b) in [DateWithin days | days <= 3]
        commonText build a b =
            let
                shared = Set.toAscList (Set.intersection (terms a) (terms b))
            in
                [build shared | not (null shared)]
        terms = maybe Set.empty (Set.fromList . T.words . T.toCaseFold)
