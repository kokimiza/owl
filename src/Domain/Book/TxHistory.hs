-- | 帳簿の Tx の全体と、親子関係による絞り込み・並べ替え・再生（設計書 9.3・9.6）。
module Domain.Book.TxHistory
    ( TxHistory
    , HistoryError (..)
    , lineageOf
    , ancestorsOf
    , unionOfAncestors
    , sortByParents
    , replay
    , replayUpTo
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Replay (TransactionError, replayHistory)
import Domain.Book.State (BookState)
import Domain.Book.Transaction
import Domain.Event (DomainEvent)
import Domain.Shared.Id (Id, Kind (KTx))


-- | Tx のヘッダとイベント。並びに意味はない。
type TxHistory = [(TxHeader, [DomainEvent])]


data HistoryError
    = BrokenLineage [LineageError]
    | ReplayFailed TransactionError
    deriving stock (Eq, Show)


lineageOf :: TxHistory -> Either HistoryError Lineage
lineageOf = first BrokenLineage . linearize . map fst


parentsIn :: TxHistory -> Map (Id 'KTx) [Id 'KTx]
parentsIn txs = Map.fromList [(txId h, txParents (txLink h)) | (h, _) <- txs]


-- | その Tx と、親をたどって届くすべての Tx。
ancestorsOf :: TxHistory -> Id 'KTx -> Set (Id 'KTx)
ancestorsOf txs = go Set.empty . (: [])
    where
        parents = parentsIn txs
        go seen = \case
            [] -> seen
            x : rest
                | x `Set.member` seen -> go seen rest
                | otherwise -> go (Set.insert x seen) (Map.findWithDefault [] x parents <> rest)


unionOfAncestors :: Foldable f => TxHistory -> f (Id 'KTx) -> Set (Id 'KTx)
unionOfAncestors txs = foldMap (ancestorsOf txs) . toList


-- | 親がすべて先に並ぶ順（同順位は Tx ID 順）。
sortByParents :: TxHistory -> Set (Id 'KTx) -> [Id 'KTx]
sortByParents txs = go
    where
        parents = parentsIn txs
        go remaining = case filter ready (Set.toAscList remaining) of
            [] -> Set.toAscList remaining
            next : _ -> next : go (Set.delete next remaining)
            where
                ready i = not (any (`Set.member` remaining) (Map.findWithDefault [] i parents))


-- | 親子関係の順に再生する。
replay :: TxHistory -> Either HistoryError BookState
replay txs = do
    lineage <- lineageOf txs
    let
        events = Map.fromList [(txId h, es) | (h, es) <- txs]
    first ReplayFailed $
        replayHistory [(h, Map.findWithDefault [] (txId h) events) | h <- lineageOrder lineage]


-- | その Tx までの系列だけを再生する。
replayUpTo :: TxHistory -> Id 'KTx -> Either HistoryError BookState
replayUpTo txs tip = replay (filter ((`Set.member` reachable) . txId . fst) txs)
    where
        reachable = ancestorsOf txs tip
