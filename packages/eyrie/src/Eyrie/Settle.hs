-- | 確かめ終えたコミットを、履歴のファイルとして置く（設計書 5.3）。
module Eyrie.Settle
    ( Envelope (..)
    , settle
    , differences
    , equivocal
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Name
import Eyrie.Pack (fullest, large)
import Eyrie.Record
import Eyrie.Store


data Envelope = Envelope {
    contained :: CommitId
    , called :: Name
    , sealed :: ByteString
    }


type Settling = ExceptT StoreFailure IO


{- | 渡された順（親が先）に置くので、途中で止まっても、置いたものは親がそろっている（EI-1）。置いた場所と、その大きさを返す。

小さいものが 256 件たまったら、初めからまとめて置く。長い履歴を受け取るときに、一件ごとに同期しないためである。

同じ名前のファイルがすでにあれば、壊れたものなら置き換える。別のコミットなら、一件だけのまとめたファイルとして、両方を残す
（FR-EYR-015）。
-}
settle :: Writer -> Set Path -> [Envelope] -> Settling [(Path, Int, [CommitId])]
settle w broken = go [] 0 (0 :: Int)
    where
        go run count total = \case
            [] -> singly run
            e : rest
                | size >= large -> (<>) <$> singly (e : run) <*> go [] 0 0 rest
                | count + 1 == (256 :: Int) || total + size > fullest - large ->
                    (:) <$> together (reverse (e : run)) <*> go [] 0 0 rest
                | otherwise -> go (e : run) (count + 1) (total + size) rest
                where
                    size = BS.length (sealed e)

        singly = traverse alone . reverse
        alone e =
            created path (sealed e) >>= \case
                True -> pure (path, BS.length (sealed e), [contained e])
                False
                    | Set.member path broken ->
                        (path, BS.length (sealed e), [contained e]) <$ ExceptT (replace w path (sealed e))
                    | otherwise -> together [e]
            where
                path = CommitFile (called e)
        together es = do
            path <- lift (PackFile <$> fresh 16 mkName)
            let
                bytes = fileOf path (map sealed es)
            made <- created path bytes
            if made
                then pure (path, BS.length bytes, map contained es)
                else throwE (Faulty "name already taken")
        created path bytes =
            ExceptT (createNew w path bytes) >>= \case
                Created -> pure True
                AlreadyThere -> pure False
                MayVanish failure -> throwE failure


-- | 開いた後に、ほかの書き手が足したファイルと、なくなったファイル。
differences
    :: Record s permission event state violation -> ExceptT StoreFailure IO (Set Path, Set Path)
differences r = do
    present <- Set.unions <$> traverse (fmap found . ExceptT . list (store r)) [Commits, Packs]
    let
        known = Map.keysSet (files r)
    pure (Set.difference present known, Set.difference known present)


-- | 同じ名前で中身の違うコミット。どちらかを選ばず、両方を示す（FR-EYR-015）。
equivocal :: Record s permission event state violation -> Map Name (Set CommitId)
equivocal r =
    Map.filter
        ((> 1) . Set.size)
        (Map.fromListWith Set.union [(named k, Set.singleton i) | (i, k) <- Map.toList (everyKept r)])
