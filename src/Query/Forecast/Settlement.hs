{- | 決済時期のモデルの選び方（設計書 6.24.7.2、FR-MGT-007）。

決済の記録が足りる取引先はその取引先の、足りなければ取引先の区分の推定を使う。区分も足りなければ、全体の推定で補う。
どの区分も足りなければ、確率的な予測を出さない。
-}
module Query.Forecast.Settlement
    ( SettlementModels (..)
    , minimumSettled
    , fitSettlementModels
    , isProbabilistic
    , modelFor
    , SparseHistory (..)
    , sparseHistories
    )
where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Query.Forecast.Input
import Query.Forecast.Survival


data SettlementModels = SettlementModels {
    wholeModel :: Either ForecastError DiscreteSurvivalModel
    , segmentModels :: Map SettlementSegment DiscreteSurvivalModel
    , counterpartyModels :: Map (SettlementSegment, Text) DiscreteSurvivalModel
    , segmentSettled :: Map SettlementSegment Int
    , counterpartySettled :: Map (SettlementSegment, Text) Int
    }
    deriving stock (Eq, Show)


-- | 決済がこの件数未満なら、その範囲だけでは推定しない（6.24.7.2 の既定）。
minimumSettled :: Int
minimumSettled = 20


fitSettlementModels :: [SettlementObservation] -> SettlementModels
fitSettlementModels history =
    SettlementModels {
        wholeModel = whole
        , segmentModels = usable bySegment
        , counterpartyModels = usable byCounterparty
        , segmentSettled = Map.map settledIn bySegment
        , counterpartySettled = Map.map settledIn byCounterparty
        }
    where
        whole = fitDiscreteSurvival history
        bySegment = groupedBy (Just . soSegment)
        byCounterparty = groupedBy \o -> (soSegment o,) <$> soCounterparty o
        groupedBy :: Ord k => (SettlementObservation -> Maybe k) -> Map k [SettlementObservation]
        groupedBy key = Map.map ($ []) (Map.fromListWith (flip (.)) [(k, (o :)) | o <- history, Just k <- [key o]])
        settledIn = length . filter soSettled
        -- 使うものだけを推定する（値は遅延）。一つの区分しかなければ、全体の推定と同じ
        usable :: Map k [SettlementObservation] -> Map k DiscreteSurvivalModel
        usable groups =
            Lazy.mapMaybe (either (const Nothing) Just) $
                Lazy.map fitted (Map.filter ((>= minimumSettled) . settledIn) groups)
        fitted observations
            | length observations == length history = whole
            | otherwise = fitDiscreteSurvival observations


-- | どれかの区分で、推定に足りる決済の記録があるか。
isProbabilistic :: SettlementModels -> Bool
isProbabilistic models = not (Map.null (segmentModels models))


-- | その明細の決済時期に使うモデル。確率的な予測を出せないなら 'Nothing'。
modelFor :: SettlementModels -> ForecastItem -> Maybe DiscreteSurvivalModel
modelFor models item
    | isProbabilistic models =
        (fiCounterparty item >>= \name -> Map.lookup (segment, name) (counterpartyModels models))
            <|> Map.lookup segment (segmentModels models)
            <|> either (const Nothing) Just (wholeModel models)
    | otherwise = Nothing
    where
        segment = fiSegment item


-- | 推定に足りず、広い範囲の推定で補ったもの（決済の件数）。
data SparseHistory
    = SparseByCounterparty Text Int
    | SparseBySegment SettlementSegment Int
    deriving stock (Eq, Show)


-- | 予測の対象にある取引先・区分のうち、記録の足りないもの。
sparseHistories :: SettlementModels -> [ForecastItem] -> [SparseHistory]
sparseHistories models items =
    [ SparseByCounterparty name count
    | key@(_, name) <-
        Set.toList (Set.fromList [(fiSegment i, name) | i <- items, Just name <- [fiCounterparty i]])
    , let
        count = Map.findWithDefault 0 key (counterpartySettled models)
    , count < minimumSettled
    ]
        <> [ SparseBySegment segment count
           | segment <- Set.toList (Set.fromList (map fiSegment items))
           , let
                count = Map.findWithDefault 0 segment (segmentSettled models)
           , count < minimumSettled
           ]
