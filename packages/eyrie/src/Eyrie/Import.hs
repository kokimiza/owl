{- | 届いたコミットを取り込む（設計書 5.3）。

ここで落とすのは、壊れているか、偽りのものだけである。規則に反するものも、失効した端末が書いたものも、署名が正しければ
履歴に入れ、採否で除外する（FR-EYR-102）。統合は行わない（FR-EYR-119）。
-}
module Eyrie.Import
    ( importCommits
    , Imported (..)
    , ImportFailure (..)
    )
where

import Control.Monad (join, unless, (<$!>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Aside
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Interpret
import Eyrie.Judge (Change)
import Eyrie.Name
import Eyrie.Open
import Eyrie.Record
import Eyrie.Repair
import Eyrie.Settle
import Eyrie.Shelf
import Eyrie.Store
import Eyrie.Weigh


data Imported s permission event state violation = Imported {
    recordNow :: Record s permission event state violation
    , added :: Set CommitId
    , changed :: Map CommitId (Change permission violation)
    -- ^ 前からあったもののうち、採否が変わったもの（FR-EYR-055）
    , turnedAway :: [TurnedAway]
    , notHeld :: Int
    -- ^ 保留と隔離の場所がいっぱいで、置かなかった数。もう一度受け取れる
    }


data ImportFailure
    = -- | 開いた後に、ほかの書き手が進めた。開き直してから、もう一度取り込む
      Overtaken
    | -- | 何も置いていない
      NotImported StoreFailure
    | -- | 一部は置いたかもしれない。開き直す。もう一度取り込んでも、二重にはならない
      PartlyImported StoreFailure
    | KeysClosed KeyFailure
    | -- | 利用側の関数が例外を投げた。何も置いていない
      RaisedOnImport
    | NotSealed Unwritable
    | -- | 取り込んだが、壊れた所を直した後に、開き直せなかった
      NotReopened OpenFailure
    | -- | 手元の本文を読み直せない。何も置いていない
      NotReread Misread
    deriving stock (Eq, Show)


type Importing = ExceptT ImportFailure IO


{- | 一つの操作で、すべて取り込む。採否は、まとめて一度だけ計算する。前に保留したもののうち、足りなかったものがそろったものも、
一緒に取り込む。

途中で止まっても、置いたものは親がそろっているので、もう一度取り込めばよい。手元の履歴が壊れていたら、届いたもので直し、
開き直す（FR-EYR-101）。
-}
importCommits
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> [ByteString]
    -> IO (Either ImportFailure (Done (Imported s permission event state violation)))
importCommits r envelopes = runExceptT do
    ring <- lift (ringOf r)
    outside <- traverse (opening ring) envelopes
    retried <- ripe ring r (Map.keysSet (arrivalsIn outside)) >>= traverse (opening ring)
    let
        opened = outside <> Map.elems retried
        arrivals = arrivalsIn opened
        (again, new) = Map.partitionWithKey (\i _ -> Map.member i settled) arrivals
    weighed <-
        withExceptT
            (\CallbackFailed -> RaisedOnImport)
            (ExceptT (guarding (runExceptT (forced <$!> weigh r (commit <$> new)))))
            >>= either (throwE . NotReread) pure
    let
        erased = erasedNumbers (erasures (after weighed))
        allowed i = stripped (Map.findWithDefault IntSet.empty i erased)
        entering = Map.mapWithKey allowed (Map.restrictKeys new (Set.fromList (passed weighed)))
        gained = Map.mapMaybeWithKey (\i a -> Map.lookup i settled >>= lacking (allowed i a)) again
        aside = foldMap unopened opened <> foldMap setBack (Map.intersectionWith (,) new (rejects weighed))
    ready <- traverse sealing (mapMaybe (\i -> (i,) <$> Map.lookup i entering) (passed weighed))
    (placed, filling, (put, notKept, warned)) <-
        ExceptT . fmap (join . first NotImported) . exclusively (store r) $ \w -> runExceptT do
            (others, lost) <- withExceptT NotImported (differences r)
            unless (Set.null others && Set.null lost) (throwE Overtaken)
            withExceptT PartlyImported do
                placed <- settle w (spoiled r) ready
                withoutSpoiled r w (Set.fromList (map called ready)) (spoiled r)
                filling <- fillIn r w gained
                (placed,filling,) <$> lift (setAside r w (Map.keysSet retried) aside)
    let
        final = located placed (valuesOf <$> entering) filling put (after weighed)
        report record' = Imported record' (Set.fromList (passed weighed)) (shifts weighed) (reasons aside) notKept
    if null (unusable r)
        then do
            Done clean erasing <- lift (finishErasureSince r final)
            pure (Done (report clean) (warned <> erasing))
        else do
            Done mended also <-
                withExceptT NotReopened (ExceptT (openRecordTo (openedAt r) (application r) (custody r) (store r)))
            pure (Done (report mended) (warned <> also))
    where
        settled = everyKept r
        opening ring e = (e,) <$> withExceptT KeysClosed (ExceptT (openOne ring (label r) e))
        forced w = finished (after w) `seq` foldr seq () (rejects w) `seq` w
        sealing (i, a) = do
            nonce <- lift (fresh 24 mkNonce)
            bytes <-
                if intact a
                    then pure (arrived a)
                    else except (first NotSealed (sealCommit (sealedWith a) nonce (commit a)))
            pure (Envelope i (bodyName (bodyOf (commit a))) bytes)


-- | 前に保留したもののうち、もう一度試すもの。足りない親がそろったか、鍵が手に入ったもの。
ripe
    :: KeyRing
    -> Record s permission event state violation
    -> Set CommitId
    -> Importing (Map Path ByteString)
ripe ring r arriving = do
    keys <-
        Set.fromList . catMaybes
            <$> traverse
                (\name -> (name <$) <$> withExceptT KeysClosed (ExceptT (unlocking ring (label r) name)))
                (Set.toList (Set.fromList [name | Key name <- need <$> Map.elems (waiting r)]))
    let
        go have pending
            | Map.null ready = Map.empty
            | otherwise =
                Map.union ready (go (Set.union have (Set.fromList (mapMaybe heldAs (Map.elems ready)))) rest)
            where
                (ready, rest) = Map.partition (isMet . need) pending
                isMet = \case
                    Parents parents -> all (\p -> Set.member p have || Map.member p (everyKept r)) parents
                    Key name -> Set.member name keys
                    Upgrade -> False
    Map.mapMaybe id
        <$> Map.traverseWithKey
            (\path _ -> withExceptT NotImported (ExceptT (fetch (store r) path)))
            (go arriving (waiting r))


-- | 開けた封筒。
data Arrival = Arrival {
    arrived :: ByteString
    , sealedWith :: RecordKey
    , commit :: Commit Unverified
    , intact :: Bool
    -- ^ 封筒の中身が、'commit' と同じ
    }


-- | 同じコミットは一つにする。
arrivalsIn :: Foldable t => t (ByteString, Opened) -> Map CommitId Arrival
arrivalsIn = foldl' add Map.empty
    where
        add found' = \case
            (e, Opened key c) -> Map.insertWith (flip alike) (identityOf c) (Arrival e key c True) found'
            _ -> found'


-- | 二つの写しに分かれて届いた値は、合わせる。
alike :: Arrival -> Arrival -> Arrival
alike a b
    | valuesOf b `IntSet.isSubsetOf` valuesOf a = a
    | valuesOf a `IntSet.isSubsetOf` valuesOf b = b
    | otherwise = a {commit = filledFrom (commit b) (commit a), intact = False}


valuesOf :: Arrival -> IntSet
valuesOf = valuesHeld . bodyOf . commit


-- | 抹消の宣言がある値は、置く前に除く。
stripped :: IntSet -> Arrival -> Arrival
stripped numbers a
    | IntSet.disjoint numbers (valuesOf a) = a
    | otherwise =
        a {
            commit = withoutValues (Set.fromDistinctAscList (IntSet.toAscList numbers)) (commit a)
            , intact = False
            }


-- | 手元に中身がなく、届いた方にはある値。
lacking :: Arrival -> Kept -> Maybe (Commit Unverified, IntSet)
lacking a k
    | IntSet.null more = Nothing
    | otherwise = Just (commit a, more)
    where
        more = IntSet.difference (valuesOf a) (IntSet.unions (Map.elems (copies k)))


unopened :: (ByteString, Opened) -> Aside
unopened (e, opened) = case opened of
    Opened _ _ -> mempty
    Locked name -> sorting e Nothing (Later (Key name))
    Illegible (Newer _) -> sorting e Nothing (Later Upgrade)
    Illegible reason -> sorting e Nothing (Never (Spoiled reason))


setBack :: (Arrival, Verdict) -> Aside
setBack (a, verdict) = sorting (arrived a) (Just (identityOf (commit a))) verdict


-- | 置いた場所を、記録に書き入れる。
located
    :: [(Path, Int, [CommitId])]
    -> Map CommitId IntSet
    -> (Map Path Int, Map CommitId IntSet)
    -> Map Path Held
    -> Record s permission event state violation
    -> Record s permission event state violation
located placed values (sizes, filled) held' r =
    r {
        kept = Map.mapWithKey here (kept r)
        , unread = [(f, here (identity f) k) | (f, k) <- unread r]
        , files = Map.unions [sizes, Map.fromList [(path, size) | (path, size, _) <- placed], files r]
        , waiting = stillNeeding (`Map.member` everyKept r) <$> held'
        }
    where
        places = Map.fromList [(i, path) | (path, _, is) <- placed, i <- is]
        here i k = case (Map.lookup i places, Map.lookup i filled) of
            (Just path, _) -> k {copies = Map.singleton path (Map.findWithDefault IntSet.empty i values)}
            (_, Just more) -> k {copies = IntSet.union more <$> copies k}
            _ -> k
