-- | 先端を合わせる（設計書 3.7）と、解決で外すもの（設計書 3.8）。
module Eyrie.Judge.Join
    ( Joining (..)
    , Resolutions
    , joinHeads
    , droppedBy
    , misplacedDrops
    , dropsAt
    )
where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.IntSet (IntSet)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Set (Set)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Judgement


-- | あるコミットの祖先（自分を含む）にある、採用された解決。
type Resolutions = IntSet


-- | 合わせるときに引くもの。
data Joining permission violation state m = Joining {
    joiningHistory :: History permission
    , resolutionsAt :: Number -> Resolutions
    , stateAfter :: Number -> m state
    -- ^ 採用されたコミットまでの状態
    , adoptedAt :: Number -> Bool
    , rivals :: Map Principal IntSet
    -- ^ 一度だけ使える主体の、二つ以上ある使用
    , applying :: state -> Number -> m (Either violation state)
    -- ^ 採用されたコミットのイベントを当てる。イベントのないコミットと、除外されたコミットは何もしない
    }


{- | すべての先端の祖先を合わせた状態。@extra@ は、いま判断している解決が外すもの。

__どの先端を土台にしても__、残りを当てて落ちないことを求める。残高の範囲で出して入れた枝のように、当てる順で落ちたり
通ったりするものがあり、土台を一つだけ選ぶと、識別子を選べる書き手が結果を選べるからである。
-}
joinHeads
    :: Monad m
    => Joining permission violation state m
    -> state
    -> IntSet
    -> NonEmpty Number
    -> m (Either (Clash violation) state)
joinHeads env initial extra heads
    | twice : _ <- usedTwice = pure (Left twice)
    | clash : _ <- sort [if both then Left (min m r, max m r) else Right (m, r) | (m, r, both) <- found] =
        pure (Left (either (uncurry Disagree) (uncurry BuiltOnDropped) clash))
    | otherwise = case filter keepsBase (sortOn (idOf history) (toList heads)) of
        [] -> replay Nothing (pure initial) within
        base : others -> do
            result <- from base
            foldM (\r h -> either (pure . Left) (const ((r <*) <$> from h)) r) result others
    where
        history = joiningHistory env
        within = ancestors history (toList heads)
        -- 解決で外しても、使ったことは消えない。どちらを残すかは、履歴の外で選ぶ
        usedTwice =
            [ UsedTwice p x y
            | (p, together) <- Map.toList (rivals env)
            , x : y : _ <-
                [sort (foldMap (toList . idOf history) (IntSet.toList (IntSet.intersection together within)))]
            ]
        found = contradictions env (IntSet.difference within dropped) effective
        resolutions = foldMap (resolutionsAt env) heads
        (effective, dropped) = droppedBy history extra resolutions
        -- 外すものが、その先端だけのときと変わらなければ、先端の状態から続けられる
        keepsBase h
            | IntSet.null extra && resolutionsAt env h == resolutions = True
            | otherwise =
                -- 先端では効いていた解決が外されたときも、その解決がここに現れる
                let
                    own = snd (droppedBy history IntSet.empty (resolutionsAt env h))
                in
                    not (any (\d -> isWithin history d h) (IntSet.toList (IntSet.difference dropped own)))
        from h = replay (idOf history h) (stateAfter env h) (beyond history [h] (toList heads))
        replay base begins members = do
            s <- begins
            -- 外したものも含めて並べてから除く。先に除くと、間を外された前後の、親子の順が分からなくなる
            foldM (apply base) (Right s) (filter (`IntSet.notMember` dropped) (inOrder history members))
        apply base result n = case result of
            Left c -> pure (Left c)
            Right s -> do
                next <- applying env s n
                pure case (next, idOf history n) of
                    (Left v, Just i) -> Left (Refuses base i v)
                    (Left _, Nothing) -> Right s
                    (Right s', _) -> Right s'


{- | 効いている解決と、外されるもの。解決の指示は、後の解決がその解決を外せば効かない。
外せるのは祖先だけなので、番号の大きい方から一度見れば決まる。
-}
droppedBy :: History permission -> IntSet -> Resolutions -> ([Number], IntSet)
droppedBy history extra = foldl' settle ([], extra) . IntSet.toDescList
    where
        settle (effective, dropped) r
            | IntSet.member r dropped = (effective, dropped)
            | otherwise = (r : effective, IntSet.union dropped (dropsAt history r))


dropsAt :: History permission -> Number -> IntSet
dropsAt history n = case lineageAt history n of
    Just (Resolution _ drops _) -> IntSet.fromList (foldMap (toList . numberOf history) drops)
    _ -> IntSet.empty


{- | 効いている解決が外したものの上に、その解決を知らずに書かれたコミット（FR-EYR-054）。

残すと、書いた者が見ていた前提のないまま、続きだけを当てることになる。書いた者から見ても外れていたものは、数えない。別の解決で
同じものを外していたときである。統合は、書いた者の判断を含まないので数えない。
-}
contradictions
    :: Joining permission violation state m -> IntSet -> [Number] -> [(CommitId, CommitId, Bool)]
contradictions env live effective =
    [ (i, j, isResolution m)
    | not (null effective)
    , (resolutions, written) <- Map.toList byView
    , let
        unseen = snd (droppedBy history IntSet.empty resolutions)
    , r <- effective
    , let
        relied = IntSet.difference (dropsAt history r) unseen
    , not (IntSet.null relied)
    , m <- IntSet.toList (IntSet.intersection written (descendants history relied live))
    , Just i <- [idOf history m]
    , Just j <- [idOf history r]
    ]
    where
        history = joiningHistory env
        -- 同じ解決を知っているコミットからは、外れて見えるものも同じになる
        byView =
            Map.fromListWith
                IntSet.union
                [ (resolutionsAt env n, IntSet.singleton n)
                | n <- IntSet.toList live
                , adoptedAt env n
                , any (isJust . signedBy) (lineageAt history n)
                ]
        isResolution n = case lineageAt history n of
            Just (Resolution {}) -> True
            _ -> False


-- | 解決の外す指定の誤り。祖先でないものと、外したものを親に持つのに残したもの。
misplacedDrops :: History permission -> Number -> Set CommitId -> Set CommitId
misplacedDrops history self drops = strangers <> left
    where
        inside = IntSet.delete self (ancestors history [self])
        known d = [n | Just n <- [numberOf history d], IntSet.member n inside]
        strangers = Set.filter (null . known) drops
        dropped = IntSet.fromList (foldMap known drops)
        left =
            Set.fromList
                [ i
                | not (IntSet.null dropped)
                , n <- IntSet.toList (IntSet.difference inside dropped)
                , any (`IntSet.member` dropped) (parentNumbers history n)
                , Just i <- [idOf history n]
                ]
