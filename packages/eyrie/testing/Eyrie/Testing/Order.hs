{- | 利用側の規則が、並行するコミットの順によらないことを試す部品（FR-EYR-118）。

見つけるのは反例である。通ったことは、順によらないことの証明ではない。
-}
module Eyrie.Testing.Order (Swapped (..), swapDefects) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie


-- | 入れ替えると結果が変わる、並行する二つ。
data Swapped key state violation = Swapped {
    firstOne :: key
    , secondOne :: key
    , inOrder :: Either violation state
    , reversed :: Either violation state
    }
    deriving stock (Eq, Show)


{- | 親子関係を守ったランダムな並べ方を一つ作って順に当て、その途中のすべての状態で、並行する二つを入れ替えて比べる。

比べるのは、その状態に対してどちらも単独で正しい組だけである。両方の順で落ちるか、両方の順で通って同じ状態になればよい。
-}
swapDefects
    :: Ord key
    => (state -> state -> Bool)
    -> Rule commit state violation
    -> Map key (Set key, commit)
    -> Gen [Swapped key state violation]
swapDefects same (Rule initial apply) commits = do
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
        at key state = maybe (Right state) (\(_, commit) -> apply commit state) (Map.lookup key commits)
        compared state a b = case (at a state, at b state) of
            (Right afterA, Right afterB)
                | not (agree (at b afterA) (at a afterB)) -> [Swapped a b (at b afterA) (at a afterB)]
            _ -> []
        agree x y = case (x, y) of
            (Left _, Left _) -> True
            (Right s, Right t) -> same s t
            _ -> False
