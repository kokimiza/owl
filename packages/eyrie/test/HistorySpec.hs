module HistorySpec (spec) where

import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


spec :: Spec
spec = describe "EI-1 EI-2 履歴" do
    it "FR-EYR-045 keeps a commit out until its parents arrive, and takes it then" do
        let
            (a, b) = (sampleId 1, sampleId 2)
            first = deposit a origin
            second = deposit b a
        early <- receive [second] (founding origin)
        refusedEntry early `shouldBe` Map.singleton b (MissingParents (pure a))
        adoptedHeads (evaluation early) `shouldBe` Set.singleton origin
        later' <- receive [first, second] (founding origin)
        refusedEntry later' `shouldBe` Map.empty
        adoptedHeads (evaluation later') `shouldBe` Set.singleton b
    it "FR-EYR-012 refuses a second root and a history that does not begin with one" do
        progress <- receive [founding (sampleId 5)] (founding origin)
        refusedEntry progress `shouldBe` Map.singleton (sampleId 5) MisplacedRoot
        begun (deposit (sampleId 1) origin) `shouldBe` Just MisplacedRoot
        begun (founding origin) `shouldBe` Nothing
    it "FR-EYR-028 refuses an author whose enrolment is not among the ancestors" do
        let
            stranger = Principal (sampleId 9) 0
            unknown =
                Recorded (Footprint (sampleId 1) (Events origin (Signed stranger Set.empty Map.empty) Map.empty)) []
        progress <- receive [unknown] (founding origin)
        refusedEntry progress `shouldBe` Map.singleton (sampleId 1) UnknownSigner
    it "FR-EYR-046 merges two or more commits, none of which is an ancestor of another" do
        let
            (a, b, m) = (sampleId 1, sampleId 2, sampleId 3)
            merge ps = Recorded (Footprint m (Merge (Set.fromList ps))) []
        one <- receive [deposit a origin, merge [a]] (founding origin)
        refusedEntry one `shouldBe` Map.singleton m TooFewParents
        lineal <- receive [deposit a origin, deposit b a, merge [a, b]] (founding origin)
        refusedEntry lineal `shouldBe` Map.singleton m RelatedParents
        parallel' <- receive [deposit a origin, deposit b origin, merge [a, b]] (founding origin)
        refusedEntry parallel' `shouldBe` Map.empty
        adoptedHeads (evaluation parallel') `shouldBe` Set.singleton m
    it "FR-EYR-045 takes the same commits again without a change" $
        forAll (scenario Everything) \s ->
            let
                onlyOne = settled s
                repeated = continued s (later s) onlyOne
            in
                (judgements (evaluation repeated), changes repeated, refusedEntry repeated)
                    === (judgements onlyOne, Map.empty, Map.empty)
    it "FR-EYR-046 規則に渡す「知っていたか」は、親をすべてたどった答えと同じになる" $
        checkCoverage $
            forAll (scenario Everything) \s ->
                let
                    known = strictAncestors (root s : later s)
                    asked = foldMap (Set.fromList . Map.keys) [seen | Agreed _ seen <- [reading (asking s known)]]
                    sideways =
                        or
                            [ a `Set.notMember` above b && b `Set.notMember` above a
                            | a <- toList asked
                            , b <- toList asked
                            , a /= b
                            ]
                    above i = Map.findWithDefault Set.empty i known
                in
                    cover 20 sideways "分かれた記録がある"
                        . cover 60 (Set.size asked > 3) "いくつか採用された"
                        $ case reading (asking s known) of
                            Agreed _ seen -> seen === Map.restrictKeys known (Map.keysSet seen)
                            Conflicted _ -> property True
    where
        -- 状態に、記録ごとの、知っていた記録を並べる
        asking s known = runIdentity do
            let
                fetch = reads' (bodiesOf (root s : later s))
                rules = Rules (powers bank) (chosen bank) (Rule Map.empty noting)
                noting at _ seen =
                    Right (Map.insert (self at) (Set.filter (knows at) (Map.keysSet known)) seen)
                        :: Either Problem (Map.Map CommitId (Set.Set CommitId))
            evaluate rules fetch (footprint (root s)) >>= \case
                Left defect -> error (show defect)
                Right first -> evaluation <$> advance rules fetch (map footprint (later s)) first


-- | 記録ごとの、自分を除く祖先。渡すものは、親が先。
strictAncestors :: [Recorded] -> Map.Map CommitId (Set.Set CommitId)
strictAncestors = foldl' add Map.empty
    where
        add found w =
            Map.insert
                (identity (footprint w))
                (foldMap (withItself found) (parentsOf (lineage (footprint w))))
                found
        withItself found p = Set.insert p (Map.findWithDefault Set.empty p found)
