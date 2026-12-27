module OrderSpec (spec) where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Order
import Eyrie.Testing.Scenario


spec :: Spec
spec = describe "FR-EYR-118 並べ方を試す部品" do
    it "finds nothing in the bank" $
        withNumTests 500 $
            forAll (scenario Everything) \s ->
                forAll (swapDefects (==) mempty bankRule (business s)) \found -> length found === 0
    it "finds the two commits where the value written last stays" do
        found <- generate (swapDefects (==) mempty overwriting commits)
        [Set.fromList [firstOne d, secondOne d] | d <- found] `shouldBe` [both]
    it "finds the two commits where the one that came first wins without a failure" do
        found <- generate (swapDefects (==) mempty firstWins commits)
        [Set.fromList [firstOne d, secondOne d] | d <- found] `shouldBe` [both]
    it "finds nothing once the step refuses to overwrite what the commit did not know" do
        found <- generate (swapDefects (==) mempty knowing commits)
        map firstOne found `shouldBe` []
    it "accepts two commits that fail in either order" do
        found <- generate (swapDefects (==) mempty onlyOne commits)
        map firstOne found `shouldBe` []
    where
        business s =
            Map.fromList
                [ (identity (footprint w), (Set.fromList (parentsOf (lineage (footprint w))), events w))
                | w <- root s : later s
                ]
        both = Set.fromList [sampleId 1, sampleId 2]
        commits :: Map CommitId (Set CommitId, Int)
        commits =
            Map.fromList
                [(sampleId 1, (Set.empty, 10)), (sampleId 2, (Set.empty, 20)), (sampleId 3, (both, 30))]
        overwriting = Rule 0 (\_ new _ -> Right new) :: Rule Permission Int Int ()
        firstWins = Rule 0 (\_ new old -> Right (if old == 0 then new else old)) :: Rule Permission Int Int ()
        onlyOne = Rule 0 (\_ new old -> if old == 0 then Right new else Left ()) :: Rule Permission Int Int ()
        knowing :: Rule Permission Int (Maybe (Int, CommitId)) ()
        knowing =
            Rule
                Nothing
                (\at new old -> if all (knows at . snd) old then Right (Just (new, self at)) else Left ())
