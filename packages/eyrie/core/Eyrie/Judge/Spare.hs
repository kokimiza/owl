{- | 捨てても、残りの答えが変わらないコミット（FR-EYR-123）。

失効した端末は、手元の古い鍵で書き続けられる。その分の容量に上限を設けるために、どれなら捨ててよいかを決める。
-}
module Eyrie.Judge.Spare
    ( spareAmong
    , overflowing
    , spareBy
    , writerOf
    )
where

import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Boundary
import Eyrie.Judge.Judgement


{- | 権限か境界で断られ、支配イベントを含まず、子孫もすべて同じであるもの。

支配イベントは、境界の外にあっても効く（設計書 3.5）ので残す。権限を減らされただけの主体は信頼を失わず、断られたコミットでも
祖先を裏書きするので、それも残す。
-}
spareAmong
    :: Ord permission
    => History permission -> Limits permission -> IntMap (Judgement permission violation) -> IntSet
spareAmong history limits verdicts
    | not (any turnedAway verdicts) = IntSet.empty
    | otherwise =
        fst (foldl' visit (IntSet.empty, IntSet.empty) [size history - 1, size history - 2 .. 0])
    where
        turnedAway = \case
            Unauthorised _ -> True
            BeyondBoundary _ -> True
            _ -> False

        -- 二つ目は、残すものの親
        visit (spare, needed) n
            | IntSet.notMember n needed && isSpare n = (IntSet.insert n spare, needed)
            | otherwise = (spare, IntSet.union needed (IntSet.fromList (parentNumbers history n)))

        isSpare n = case lineageAt history n of
            Nothing -> False
            Just (Merge _) -> any (not . adopted) (parentNumbers history n)
            Just commit -> null (controlsOf commit) && any (unheeded commit) (IntMap.lookup n verdicts)
        adopted n = any isAdopted (IntMap.lookup n verdicts)

        -- 断られた上に、祖先の裏書きにも数えられない
        unheeded commit = \case
            Unauthorised _ -> True
            BeyondBoundary causes ->
                or
                    [ i `elem` causes
                    | p <- maybe [] (Map.keys . reliance) (signedBy commit)
                    , Just cuts <- [Map.lookup p (distrusted limits)]
                    , c <- IntSet.toList cuts
                    , Just i <- [idOf history c]
                    ]
            _ -> False


{- | 合わせて上限を超える分。多く書いた著者のものから、新しい順に選ぶ。少しだけ書いた端末の記録を、別の端末の大量の記録で
押し出させないためである。選んだものの子孫も選ぶので、残りは親について閉じている。
-}
overflowing :: History permission -> (Number -> Int) -> Int -> IntSet -> IntSet
overflowing history sizeOf allowance spare = go IntSet.empty (sum (map sizeOf (IntSet.toList spare))) shares
    where
        shares =
            foldl'
                (\m n -> Map.insertWith joined (writer n) (sizeOf n, IntSet.singleton n) m)
                Map.empty
                (IntSet.toList spare)
        joined (a, ns) (b, ms) = (a + b, IntSet.union ns ms)
        writer = writerOf history
        children =
            IntMap.fromListWith (<>) [(p, [n]) | n <- IntSet.toList spare, p <- parentNumbers history n]

        go gone total held
            | total <= allowance = gone
            | otherwise = case newest held of
                Nothing -> gone
                Just n ->
                    let
                        fallen = IntSet.toList (below gone [n])
                    in
                        go
                            (IntSet.union gone (IntSet.fromList fallen))
                            (total - sum (map sizeOf fallen))
                            (foldl' without held fallen)
        newest held =
            Set.lookupMax (Set.fromList [(bytes, who) | (who, (bytes, _)) <- Map.toList held])
                >>= \(_, who) ->
                    Map.lookup who held
                        >>= \(_, ns) -> fst <$> IntSet.maxView ns
        without held n = Map.update (lighter n) (writer n) held
        lighter n (bytes, ns)
            | IntSet.null left = Nothing
            | otherwise = Just (bytes - sizeOf n, left)
            where
                left = IntSet.delete n ns

        -- まだ選んでいない、自分と子孫
        below gone = foldl' (reach gone) IntSet.empty
        reach gone seen n
            | IntSet.member n seen || IntSet.member n gone = seen
            | otherwise = foldl' (reach gone) (IntSet.insert n seen) (IntMap.findWithDefault [] n children)


-- | 書いた主体。統合には署名がないので、最も新しい親の著者とする。根には必ず著者がいる。
writerOf :: History permission -> Number -> Maybe Principal
writerOf history n = case lineageAt history n of
    Just commit | Just signed <- signedBy commit -> Just (author signed)
    _ -> case parentNumbers history n of
        [] -> Nothing
        parents -> writerOf history (maximum parents)


-- | 捨てられるもののうち、これらの主体が書いたものと、その子孫。
spareBy :: History permission -> Set Principal -> IntSet -> IntSet
spareBy history who spare =
    descendants history spare (IntSet.filter (any (`Set.member` who) . writerOf history) spare)
