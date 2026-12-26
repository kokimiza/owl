-- | 相手に渡すコミットを選び、封筒を取り出す（設計書 5.1、5.2）。
module Eyrie.Offer
    ( summary
    , wholeHistory
    , lackedBy
    , envelopesFor
    , Batch (..)
    , OfferFailure (..)
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Exchange
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.History
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store

import Eyrie.Judge qualified as Judge


-- | 採否を決められないものも含む。自分が読めなくても、読める相手に渡せる（FR-EYR-020）。
wholeHistory :: Record permission event state violation -> History permission
wholeHistory r = fst (fitting (map fst (unread r)) (Judge.history (calculated r)))


summary :: Record permission event state violation -> Set CommitId
summary = landmarks . wholeHistory


-- | 相手の要約から、相手に渡すもの。親が先。
lackedBy :: Record permission event state violation -> Set CommitId -> [CommitId]
lackedBy = missing . wholeHistory


data Batch = Batch {
    carried :: [ByteString]
    , remaining :: [CommitId]
    -- ^ 上限に収まらなかった残り
    }


data OfferFailure
    = OfferUnread StoreFailure
    | -- | ほかの書き手がまとめて、ファイルが移った。開き直す
      OfferMoved
    | OfferLocked KeyFailure
    deriving stock (Eq, Show)


{- | 先頭から、上限までの封筒を取り出す。一件ごとに、長さと種類の 5 バイトも数える。少なくとも一つは入れる。まとめたファイルは、続けて使う間は読み直さない。

抹消の宣言があるのに、まだ消し終えていない値は、除いてから渡す。
-}
envelopesFor
    :: Record permission event state violation -> Int -> [CommitId] -> IO (Either OfferFailure Batch)
envelopesFor r limit wanted = do
    ring <- keyRing (custody r)
    runExceptT (go ring Nothing 0 [] wanted)
    where
        known = everyKept r
        left = owed r
        go ring open total taken = \case
            [] -> pure (Batch (reverse taken) [])
            whole@(i : rest) -> do
                k <- maybe (throwE OfferMoved) pure (Map.lookup i known)
                (path, inside) <- contentsOf open k
                envelope <- pick ring i (Map.findWithDefault [] (named k) inside) >>= cleaned ring i
                let
                    total' = total + BS.length envelope + 5
                if total' > limit && not (null taken)
                    then pure (Batch (reverse taken) whole)
                    else go ring (Just (path, inside)) total' (envelope : taken) rest

        contentsOf open k = case open of
            Just (path, inside) | Map.member path (copies k) -> pure (path, inside)
            _ -> case Map.keys (copies k) of
                [] -> throwE OfferMoved
                path : _ -> do
                    bytes <- withExceptT OfferUnread (ExceptT (fetch (store r) path))
                    pure (path, foldMap (byName . fst . envelopesIn path) bytes)
        byName :: [ByteString] -> Map Name [ByteString]
        byName envelopes = Map.fromListWith (<>) [(headerName h, [e]) | e <- envelopes, Right h <- [readHeader e]]

        -- 同じ名前の別のコミットがありうる（FR-EYR-015）
        pick ring i = \case
            [] -> throwE OfferMoved
            [only] -> pure only
            e : others -> do
                opened <- withExceptT OfferLocked (ExceptT (openOne ring (label r) e))
                case opened of
                    Opened _ commit | identityOf commit == i -> pure e
                    _ -> pick ring i others
        cleaned ring i e = case Map.lookup i left of
            Nothing -> pure e
            Just numbers ->
                snd
                    <$> lift
                        ( resealed
                            ring
                            (label r)
                            (const True)
                            (Just . withoutValues (Set.fromDistinctAscList (IntSet.toAscList numbers)))
                            e
                        )
