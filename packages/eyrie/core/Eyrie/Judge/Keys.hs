-- | 書くのに使ってよい鍵（設計書 3.5、FR-EYR-131）。
module Eyrie.Judge.Keys (safeKeysAt, newestOf) where

import Data.Foldable (toList)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Authority
import Eyrie.Judge.Boundary


-- | 鍵を持つ者。渡した者と、渡された者。三つ目は、どちらかのうち、採用された記録に書いてあるもの。四つ目は、渡した記録の番号。
data Holders = Holders (Set Principal) (Set Principal) (Set Principal) IntSet


instance Semigroup Holders where
    Holders g r s n <> Holders g' r' s' n' =
        Holders (Set.union g g') (Set.union r r') (Set.union s s') (IntSet.union n n')


{- | 書く者に渡してあり、持つ者のうちだれも信頼を失っていない鍵。

書く者に渡した記録のうち、少なくとも一つは採用されていなければならない。断られた記録だけが渡した鍵で書くと、鍵を渡されて
いない端末が読めない（FR-EYR-144）。断られた記録が渡した相手も、持つ者には数える。

境界の外の記録は数えない。失効した端末が、後から偽の記録を足して、よい鍵まで使えなくすることを防ぐ。その鍵を別の端末が
渡し直していれば、裏書きになるので、元の記録は境界の内側に残る。

鍵ごとに、渡した記録の番号を添えて返す。
-}
safeKeysAt
    :: Ord permission
    => History permission
    -> Standing permission
    -> Limits permission
    -> (CommitId -> Bool)
    -> (Principal -> Bool)
    -> Principal
    -> Number
    -> Map KeyName IntSet
safeKeysAt history standing limits isAdopted isSound writer here =
    Map.map (\(Holders _ _ _ at) -> at) (Map.filter isSafe handed)
    where
        handed =
            Map.fromListWith
                (<>)
                [ (key, Holders gave got (if isAdopted i then Set.union gave got else Set.empty) (IntSet.singleton n))
                | (n, controls) <-
                    IntMap.toList (IntMap.withoutKeys (effectiveControls standing) (IntMap.keysSet (boundary limits)))
                , Just i <- [idOf history n]
                , Just signed <- [signedBy =<< lineageAt history n]
                , Entrust key recipients <- Map.elems controls
                , let
                    gave = Set.singleton (author signed)
                    got = Set.map (recipientIn i) recipients
                ]
        isSafe (Holders gave got soundly _) =
            Set.member writer soundly
                && all (`Map.notMember` distrusted limits) everyone
                -- 断られた登録に付けて渡された鍵は、その主体が知っている（FR-EYR-144）
                && all isSound everyone
                -- 使い切った主体の秘密は、だれが持っているか分からない。渡した側として使ったときは、鍵を受け取っていない
                && all (`Map.notMember` uses standing) got
                && all (all (\n -> isWithin history n here) . IntSet.toList . disputedOrigins) everyone
            where
                everyone = Set.union gave got

        -- 競合している使用のうち、その主体の登録の元になったもの。どちらを残すか決まるまで、その使用の上でだけ頼る
        disputedOrigins p = Lazy.findWithDefault IntSet.empty p origins
        rivals = foldMap id (rivalUses standing)
        origins =
            Lazy.fromList
                [ (p, foldMap (originOf n) (Map.keys (reliance signed)))
                | not (IntSet.null rivals)
                , (n, controls) <- IntMap.toList (effectiveControls standing)
                , Just i <- [idOf history n]
                , Just commit <- [lineageAt history n]
                , not (null (parentsOf commit))
                , signed <- toList (signedBy commit)
                , p <- [Principal i at | (at, c) <- Map.toList controls, isEnrolment c]
                ]
        originOf :: Number -> Principal -> IntSet
        originOf n p
            -- 前の使用は祖先にあるので、最も新しいものだけを見ればよい
            | IntSet.member n rivals = IntSet.singleton n
            | otherwise = disputedOrigins p
        isEnrolment = \case
            Enrol _ -> True
            EnrolForOneUse _ -> True
            _ -> False


{- | 渡した記録の番号を添えた鍵のうち、新しい鍵に置き換わっていないもの。ある鍵を渡したどの記録も、別の鍵を渡した記録を祖先に
持てば、その別の鍵は置き換わっている。並行して作られた鍵は、どちらも残る。一つでも鍵があれば、一つは残る。
-}
newestOf :: History permission -> Map KeyName IntSet -> Set KeyName
newestOf history keys = Map.keysSet (Map.filter (\old -> not (any (`replaces` old) keys)) keys)
    where
        new `replaces` old = all (\n -> any (\m -> m /= n && isWithin history m n) (IntSet.toList old)) (IntSet.toList new)
