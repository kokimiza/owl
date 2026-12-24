-- | 記録の検索と未確定の事項（UX-013, FR-DEC-007）。
module Query.RecordSearchSpec (spec) where

import Data.Time.Calendar (addDays)
import Test.Hspec

import Data.Set qualified as Set

import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.RecordSearch
import Query.Traceability
import Support.AppFixtures
import Support.History


spec :: Spec
spec = describe "UX-013 記録の検索" $ do
    it "searches every kind but the parts of a record when no kind is named, in the order of dates" $ do
        projection <- projectTraceState . historyState <$> richHistory
        let
            found = findRecords anyRecord projection
            dates = map summaryDate found
        Set.fromList (map summaryKind found) `shouldSatisfy` (`Set.isSubsetOf` Set.fromList searchableKinds)
        length found `shouldSatisfy` (> 20)
        and (zipWith (<=) dates (drop 1 dates)) `shouldBe` True
    it "includes the first and the last day of the range, and leaves out records without a date" $ do
        projection <- projectTraceState . historyState <$> richHistory
        day <- firstOf [d | Just d <- map summaryDate (findRecords anyRecord projection)]
        let
            onDay = findRecords anyRecord {filterFrom = Just day, filterTo = Just day} projection
        onDay `shouldNotBe` []
        map summaryDate onDay `shouldSatisfy` all (== Just day)
        findRecords anyRecord {filterFrom = Just (addDays 1 day), filterTo = Just day} projection
            `shouldBe` []
    it "FR-DEC-007 lists what is waiting for the user, with the reason, and nothing in a settled book" $ do
        (settled, _) <- recordedFact 2 AsConfirmed =<< bookCreated
        reviewItems settled `shouldBe` []
        (waiting, fact) <- recordedFact 2 AsDraft =<< bookCreated
        reviewItems waiting `shouldBe` [(DraftFactReason, EntityNode (RefFact fact))]
        (proposedState, _, decision) <- proposed
        reviewItems proposedState
            `shouldContain` [(ProposedDecisionReason, EntityNode (RefDecision decision))]
