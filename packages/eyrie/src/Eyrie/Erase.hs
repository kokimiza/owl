{- | 宣言した抹消の、値を消す作業（設計書 4.5）。

何度行っても同じになる。どこで止まっても、開くときに、宣言があるのに残っている値を見つけて続ける。
-}
module Eyrie.Erase
    ( finishErasure
    , finishErasureSince
    )
where

import Control.Monad (guard, join, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Traversable (for)

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Interpret
import Eyrie.Lingering
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


-- | できなければ警告にとどめる。宣言は、すでに確定している。
finishErasure
    :: Record s permission event state violation -> IO (Done (Record s permission event state violation))
finishErasure r = do
    Done erased unfinished <- eraseKept r
    Done cleared lingering <- clearLingering erased
    pure (Done cleared (unfinished <> filter (`notElem` unfinished) lingering))


{- | 前の記録から進んだ分だけを確かめる。宣言も、待機しているものも変わっていなければ、待機と隔離は読まない。記録のたびに、
置いてあるものをすべて読み直さないためである。
-}
finishErasureSince
    :: Record s permission event state violation
    -> Record s permission event state violation
    -> IO (Done (Record s permission event state violation))
finishErasureSince earlier r
    | erasures earlier == erasures r
    , Map.keysSet (waiting r) `Set.isSubsetOf` Map.keysSet (waiting earlier) =
        eraseKept r
    | otherwise = finishErasure r


-- | 履歴にある記録から消す。
eraseKept
    :: Record s permission event state violation -> IO (Done (Record s permission event state violation))
eraseKept r
    | Map.null wanted = pure (Done r [])
    | otherwise = do
        ring <- ringOf r
        done <- exclusively (store r) \w -> runExceptT do
            present <- Set.unions <$> traverse (fmap found . ExceptT . list (store r)) [Commits, Packs]
            let
                -- 開いた後にほかの書き手がまとめていれば、値は知らないファイルに移っている
                strangers = Set.filter (`Map.notMember` files r) present
                holding = Map.keysSet (Map.unions (copies <$> Map.restrictKeys (kept r) (Map.keysSet wanted)))
            rewritten <- for (Set.toList (Set.union strangers (Set.intersection holding present))) \path ->
                fmap (path,) <$> eraseIn r ring w wanted path
            pure (Map.fromList [one | Just one <- rewritten], present)
        pure case join done of
            Left failure -> Done r [ErasureUnfinished (Just failure)]
            Right rewritten ->
                let
                    erased = erasedFrom rewritten
                in
                    Done erased [ErasureUnfinished Nothing | not (Map.null (owed erased))]
    where
        wanted = owed r
        erasedFrom (sizes, present) =
            r {
                kept = Map.union (Map.intersectionWith (emptied sizes present) wanted (kept r)) (kept r)
                , files = Map.union (Map.intersection sizes (files r)) (files r)
                }
        -- なくなったファイルの中身は、上で調べた知らないファイルにある
        emptied sizes present numbers k = k {copies = Map.mapWithKey now (copies k)}
            where
                now path held
                    | Map.member path sizes || Set.notMember path present = IntSet.difference held numbers
                    | otherwise = held


{- | 一つのファイルから値を除き、置き換える。変えるものがなければ、書かない。値が残っていないと確かめたら、ファイルの大きさを返す。

本文は変えないので、ダイジェストも署名も変わらない。元と同じ鍵で封をし直す。中身は減るだけなので、その鍵を持つ者に
新しく見えるものはない。欠けたファイルは書き直さない。欠けた跡を消すと、破損に気付けなくなる。
-}
eraseIn
    :: Record s permission event state violation
    -> KeyRing
    -> Writer
    -> Map CommitId IntSet
    -> Path
    -> ExceptT StoreFailure IO (Maybe Int)
eraseIn r ring w wanted path =
    ExceptT (fetch (store r) path) >>= \case
        Nothing -> pure Nothing
        Just bytes -> do
            let
                (envelopes, cut) = envelopesIn path bytes
            (looked, rewritten) <- lift (unzip <$> traverse without envelopes)
            let
                file = fileOf path rewritten
            if cut /= Nothing
                then pure Nothing
                else do
                    unless (rewritten == envelopes) (ExceptT (replace w path file))
                    pure (BS.length file <$ guard (Set.isSubsetOf expected (Set.fromList [i | Just i <- looked])))
    where
        -- このファイルにあるはずのもの。見つからなければ、壊れていて、値の暗号文が残っているかもしれない
        expected =
            Map.keysSet (Map.filter (Map.member path . copies) (Map.restrictKeys (kept r) (Map.keysSet wanted)))
        targets :: Set Name
        targets = Set.fromList [named k | k <- Map.elems (Map.restrictKeys (kept r) (Map.keysSet wanted))]

        without = resealed ring (label r) (`Set.member` targets) \commit ->
            let
                numbers =
                    IntSet.intersection
                        (valuesHeld (bodyOf commit))
                        (Map.findWithDefault IntSet.empty (identityOf commit) wanted)
            in
                if IntSet.null numbers
                    then Nothing
                    else Just (withoutValues (Set.fromDistinctAscList (IntSet.toAscList numbers)) commit)
