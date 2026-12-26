{- | 宣言した抹消の、値を消す作業（設計書 4.5）。

何度行っても同じになる。どこで止まっても、開くときに、宣言があるのに残っている値を見つけて続ける。
-}
module Eyrie.Erase
    ( finishErasure
    )
where

import Control.Monad (guard, join, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.ByteString (ByteString)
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
import Eyrie.Format.Envelope
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


-- | できなければ警告にとどめる。宣言は、すでに確定している。
finishErasure
    :: Record permission event state violation -> IO (Done (Record permission event state violation))
finishErasure r
    | Map.null wanted = pure (Done r [])
    | otherwise = do
        ring <- keyRing (custody r)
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
    :: Record permission event state violation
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

        -- 値が残っていないと確かめたコミットと、置き換える封筒
        without :: ByteString -> IO (Maybe CommitId, ByteString)
        without envelope
            | either (const False) ((`Set.member` targets) . headerName) (readHeader envelope) =
                openOne ring (label r) path envelope >>= \case
                    Right (Opened key commit) -> do
                        let
                            here = identityOf commit
                            numbers = IntSet.intersection (valuesHeld (bodyOf commit)) (Map.findWithDefault IntSet.empty here wanted)
                            emptied = withoutValues (Set.fromDistinctAscList (IntSet.toAscList numbers)) commit
                        if IntSet.null numbers
                            then pure (Just here, envelope)
                            else
                                either (const (Nothing, envelope)) (Just here,) . (\nonce -> sealCommit key nonce emptied)
                                    <$> fresh 24 mkNonce
                    _ -> pure (Nothing, envelope)
            | otherwise = pure (Nothing, envelope)
