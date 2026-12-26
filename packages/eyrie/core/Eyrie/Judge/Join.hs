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
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)

import Data.IntSet qualified as IntSet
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
    | Just (a, b) <- Set.lookupMin (disagreements history (resolutionsAt env) effective) =
        pure (Left (Disagree a b))
    | otherwise = case filter keepsBase (sortOn (idOf history) (toList heads)) of
        [] -> replay Nothing (pure initial) (ancestors history (toList heads))
        base : others -> do
            result <- from base
            foldM (\r h -> either (pure . Left) (const ((r <*) <$> from h)) r) result others
    where
        history = joiningHistory env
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
        from h = replay (idOf history h) (stateAfter env h) (beyond history h (toList heads))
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


{- | 並行する二つの解決のうち、選択の違うもの（FR-EYR-054）。

一方が外し、もう一方がそれを祖先に持ちながら外さなかったら、違う選択である。知らなかっただけなら、違いに数えない。
-}
disagreements
    :: History permission -> (Number -> Resolutions) -> [Number] -> Set (CommitId, CommitId)
disagreements history at effective =
    Set.fromList
        [ (min i j, max i j)
        | (a, rest) <- pairs effective
        , b <- rest
        , not (IntSet.member a (at b)) && not (IntSet.member b (at a))
        , differs a b || differs b a
        , Just i <- [idOf history a]
        , Just j <- [idOf history b]
        ]
    where
        differs a b =
            any
                (\d -> isWithin history d b)
                (IntSet.toList (IntSet.difference (dropsAt history a) (dropsAt history b)))
        pairs = \case
            [] -> []
            x : xs -> (x, xs) : pairs xs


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
