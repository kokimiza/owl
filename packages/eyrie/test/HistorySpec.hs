module HistorySpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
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
