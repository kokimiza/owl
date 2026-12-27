{- | 利用側の規則が、並行するコミットの順によらないことを試す部品（FR-EYR-118）。

見つけるのは反例である。通ったことは、順によらないことの証明ではない。
-}
module Eyrie.Testing.Order (Swapped (..), swapDefects) where

import Data.List (sortOn)
import Data.Map.Lazy (Map)
import Data.Set (Set)
import Test.QuickCheck

import Data.Map.Lazy qualified as Map
import Data.Set qualified as Set

import Eyrie


-- | 入れ替えると結果が変わる、並行する二つ。
data Swapped state violation = Swapped {
    firstOne :: CommitId
    , secondOne :: CommitId
    , inOrder :: Either violation state
    , reversed :: Either violation state
    }
    deriving stock (Eq, Show)


{- | 親子関係を守ったランダムな並べ方を一つ作って順に当て、その途中のすべての状態で、並行する二つを入れ替えて比べる。

規則が権限の状態を見るなら、コミットごとの、書いた時点のものを渡す。

比べるのは、その状態に対してどちらも単独で正しい組だけである。両方の順で落ちるか、両方の順で通って同じ状態になればよい。
-}
swapDefects
    :: (state -> state -> Bool)
    -> (CommitId -> Authority permission)
    -> Rule permission commit state violation
    -> Map CommitId (Set CommitId, commit)
    -> Gen [Swapped state violation]
swapDefects same authorityOf' (Rule initial apply) commits = do
    priorities <- vectorOf (Map.size commits) (chooseInt (0, 1_000_000))
    let
        rank = Map.fromList (zip (Map.keys commits) priorities)
        go here state waiting = case sortOn (`Map.lookup` rank) (Map.keys (Map.filter ((`Set.isSubsetOf` here) . fst) waiting)) of
            [] -> []
            next : others ->
                [d | other <- others, d <- compared state next other]
                    <> go (Set.insert next here) (either (const state) id (at next state)) (Map.delete next waiting)
    pure (go Set.empty initial commits)
    where
        at key state =
            maybe
                (Right state)
                (\(_, commit) -> apply (Standpoint key (`Set.member` above key) (authorityOf' key)) commit state)
                (Map.lookup key commits)
        ancestry = Map.map (\(ps, _) -> Set.union ps (foldMap above ps)) commits
        above key = Map.findWithDefault Set.empty key ancestry
        compared state a b = case (at a state, at b state) of
            (Right afterA, Right afterB)
                | not (agree (at b afterA) (at a afterB)) -> [Swapped a b (at b afterA) (at a afterB)]
            _ -> []
        agree x y = case (x, y) of
            (Left _, Left _) -> True
            (Right s, Right t) -> same s t
            _ -> False
