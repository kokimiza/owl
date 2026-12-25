{- | 並行する Tx の順の入れ替え（設計書 13.18、DR-013、INV-009）。

競合（9.11.7 の MG1・MG2）しない Tx は、どの順に適用しても帳簿の内容が同じになる。統合 Tx の再生の順が
どの端末でも同じ会計の内容を与えることは、この性質に頼っている。
-}
module Domain.Book.IndependenceSpec (spec) where

import Data.Foldable (toList)
import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (applyEvent, emptyBookState)
import Domain.Event (DomainEvent, isBookWide, touchedRecords)
import Support.History


-- | 競合しない：どちらも帳簿全体に効かず、言及する記録が重ならない。
independent :: [DomainEvent] -> [DomainEvent] -> Bool
independent a b =
    not (any isBookWide (a <> b))
        && Set.disjoint (foldMap touchedRecords a) (foldMap touchedRecords b)


{- | 競合する Tx どうしの前後（前提の記録・取り消す相手など）だけを守った、任意の並べ替え。
各 Tx について、先に置かなければならない Tx の番号を求め、置ける Tx から一つずつ選ぶ。
-}
reordered :: [[DomainEvent]] -> Gen [Int]
reordered txs = go (Map.fromList [(i, mustFollow i a) | (i, a) <- numbered])
    where
        numbered = zip [0 ..] txs
        mustFollow i a = Set.fromList [j | (j, b) <- takeWhile ((< i) . fst) numbered, not (independent a b)]
        go :: Map.Map Int (Set Int) -> Gen [Int]
        go waiting = case Map.keys (Map.filter Set.null waiting) of
            [] -> pure []
            ready -> do
                next <- elements ready
                (next :) <$> go (Set.delete next <$> Map.delete next waiting)


spec :: Spec
spec = parallel $ describe "13.18 DR-013 競合しない Tx の順の入れ替え" $ do
    history <- runIO (map (toList . snd) . historyTxs <$> richHistory)
    let
        table = Map.fromList (zip [0 ..] history)
        stateIn order = foldl' applyEvent emptyBookState (concat [Map.findWithDefault [] i table | i <- order])
        inOrder = [0 .. length history - 1]
        recordedState = stateIn inOrder
    it "gives the same book in every order that keeps conflicting transactions in place" $
        checkCoverage $
            forAll (reordered history) \order ->
                let
                    -- 記録した順の隣どうしではない並びが、履歴の 4 分の 1 以上ある
                    moved = length [() | (a, b) <- zip order (drop 1 order), b /= a + 1]
                in
                    cover 90 (moved * 4 >= length order) "widely reordered" $
                        length order === length history .&&. stateIn order === recordedState
    it "gives another book when conflicting transactions swap, so the rule above is not vacuous" $
        [ ()
        | (i, a, b) <- zip3 [0 ..] history (drop 1 history)
        , not (independent a b)
        , let
            swapped = take i inOrder <> [i + 1, i] <> drop (i + 2) inOrder
        , stateIn swapped /= recordedState
        ]
            `shouldSatisfy` (not . null)
