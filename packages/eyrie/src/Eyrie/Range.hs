-- | 履歴の本文を、正準順に読んでは手放す（設計書 6.5、NFR-EYR-001）。
module Eyrie.Range
    ( foldCommits
    , foldWithValues
    , Range (..)
    , rangeFrom
    , ancestorsOf
    , excluding
    , matching
    , rangeTips
    , wholeRange
    , precedes
    , Judged (..)
    )
where

import Control.Monad (foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Document (Plain)
import Eyrie.History
import Eyrie.Judge.Judgement
import Eyrie.Record
import Eyrie.Shelf

import Eyrie.Judge qualified as Judge


{- | 'upTo' のものとその祖先から、'notIn' のものとその祖先を除いたうち、足跡が 'picking' に当てはまるもの。当てはまらない
ものの本文は、読まない。
-}
data Range s permission = Range {
    upTo :: Set (CommitRef s)
    , notIn :: Set (CommitRef s)
    , picking :: Footprint permission -> Bool
    }


-- | 指定した点とその祖先。空集合なら一件も読まない。
rangeFrom :: Set (CommitRef s) -> Range s permission
rangeFrom tips' = Range tips' Set.empty (const True)


ancestorsOf :: NonEmpty (CommitRef s) -> Range s permission
ancestorsOf = rangeFrom . Set.fromList . toList


rangeTips :: Range s permission -> Set (CommitRef s)
rangeTips = upTo


-- | 既に除いた祖先は戻さない。
excluding :: Set (CommitRef s) -> Range s permission -> Range s permission
excluding refs range = range {notIn = notIn range <> refs}


-- | すべての条件を満たす足跡だけを読む。
matching :: (Footprint permission -> Bool) -> Range s permission -> Range s permission
matching condition range = range {picking = \f -> picking range f && condition f}


-- | 除外されたものも含む、すべて。
wholeRange :: Record s permission event state violation -> Range s permission
wholeRange r =
    Range
        (Set.fromList [CommitRef i | n <- IntSet.toList (tips h), Just i <- [idOf h n]])
        Set.empty
        (const True)
    where
        h = Judge.history (calculated r)


{- | そのコミットと祖先に、含まれるか。

先端が分かれている間に一つの先端の上へ書くとき、書いた者が知っていたことを、受け取った側と同じに見るのに使う。
-}
precedes :: Record s permission event state violation -> CommitRef s -> CommitId -> Bool
precedes r (CommitRef top) i = or (isWithin h <$> numberOf h i <*> numberOf h top)
    where
        h = Judge.history (calculated r)


-- | 中身は、統合にはない。
data Judged permission event violation = Judged {
    judgedFootprint :: Footprint permission
    , judgedAs :: Judgement permission violation
    , judgedEntry :: Maybe (Entry event)
    }


{- | 本文は、渡した後は持たない。畳み込む関数の結果が本文をつかめば、その分は残る。畳み込みの途中の値は、一つごとに外側まで
計算する。
-}
foldCommits
    :: Record s permission event state violation
    -> Range s permission
    -> (a -> Judged permission event violation -> a)
    -> a
    -> IO (Either Misread a)
foldCommits r range f = folding (\_ _ -> pure ()) r range (\done j () -> f done j)


{- | 'foldCommits' と同じ順で、抹消できる値の中身も渡す。中身は、値の番号で引く。抹消の宣言があるものと、届いていないものは、
入れない。画面に見せるためのもので、規則には渡さない。
-}
foldWithValues
    :: Record s permission event state violation
    -> Range s permission
    -> (a -> Judged permission event violation -> IntMap Plain -> a)
    -> a
    -> IO (Either Misread a)
foldWithValues r = folding unerased r
    where
        unerased shelf i = case Map.lookup i (kept r) of
            Nothing -> throwE (Gone i)
            Just k ->
                IntMap.filterWithKey (\n _ -> Set.notMember (ValueRef i n) (erasures r))
                    <$> valuesFrom shelf (Map.keysSet (files r)) i k


folding
    :: (Shelf -> CommitId -> ExceptT Misread IO b)
    -> Record s permission event state violation
    -> Range s permission
    -> (a -> Judged permission event violation -> b -> a)
    -> a
    -> IO (Either Misread a)
folding alongside r range f start' = runExceptT do
    tops <- traverse number (Set.toList (upTo range))
    bases <- traverse number (Set.toList (notIn range))
    shelf <- lift (shelfOf r)
    let
        reading' = entriesFrom (application r) shelf (Map.keysSet (files r)) (kept r) Map.empty
        next !done n = case (,) <$> (Footprint <$> idOf h n <*> lineageAt h n) <*> judged n of
            Just (print', verdict) | picking range print' -> do
                content <- if hasEntry (lineage print') then Just <$> reading' (identity print') else pure Nothing
                more <- alongside shelf (identity print')
                pure $! f done (Judged print' verdict content) more
            _ -> pure done
    foldM next start' (inOrder h (beyond h bases tops))
    where
        h = Judge.history (calculated r)
        judged n = idOf h n >>= Judge.judgementOf (calculated r)
        number (CommitRef i) = maybe (throwE (Gone i)) pure (numberOf h i)
        hasEntry = \case
            Merge _ -> False
            _ -> True
