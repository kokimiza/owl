-- | 二つの端末の間で、足りないコミットを求める（設計書 5.1）。通信を伴わない、純粋な計算である。
module Eyrie.Exchange
    ( landmarks
    , missing
    )
where

import Data.Foldable (toList)
import Data.Set (Set)

import Data.IntSet qualified as IntSet
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History


{- | 自分の履歴を、相手に伝える目印。先端と、加えた順の末尾から 1・2・4・8… 件前と、根。

先端だけでは、相手がその先端を知らないときに、どこまでが共通か分からない。先端が多すぎるときは新しいものに限る。足りない分は
余計に届くだけで、漏れにはならない。
-}
landmarks :: History permission -> Set CommitId
landmarks history = Set.fromList (foldMap (toList . idOf history) (IntSet.toList chosen))
    where
        chosen = IntSet.fromList (0 : newestTips <> takeWhile (> 0) [size history - 2 ^ k | k <- [0 :: Int ..]])
        newestTips = take 1024 (IntSet.toDescList (tips history))


{- | 相手にないコミットを、親を先に並べる。除くのは、相手の目印の祖先だけである。相手の履歴は親について閉じているので、
相手にないものは漏れない。相手が持つものが混ざることはある。
-}
missing :: History permission -> Set CommitId -> [CommitId]
missing history theirs =
    foldMap
        (toList . idOf history)
        (IntSet.toAscList (beyond history known (IntSet.toList (tips history))))
    where
        known = [n | i <- Set.toList theirs, Just n <- [numberOf history i]]
