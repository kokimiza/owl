-- | 前払・前受の期間配分の読み取りモデル（設計書 6.34.5）。
module Query.ApportionmentViewSpec (spec) where

import Data.Foldable (toList)
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Contract.Apportionment
import Query.ApportionmentView
import Support.Fixtures
import Support.History (History (..), richHistory)


firstAt :: Day -> Maybe Day -> IO ApportionmentView
firstAt today asOf = do
    history <- richHistory
    let
        views =
            apportionmentViews
                today
                asOf
                [(header, toList events) | (header, events) <- historyTxs history]
                (historyState history)
    case [v | v <- views, apportionmentNumber (apportionmentAsOf v) == 1] of
        [view] -> pure view
        other -> fail ("expected one apportionment, got " <> show (length other))


-- 見本：2027-04-01 から 1 年の前払 12 万円を、2027-12-31 に終えた
spec :: Spec
spec = describe "6.34.5 期間配分" $ do
    it "FR-SCH-008 allocates up to the day before it ended, however late the reference day is" $ do
        map allocatedThrough <$> traverse (`firstAt` Nothing) [day 2027 12 31, day 2028 6 30]
            `shouldReturn` [day 2027 12 30, day 2027 12 30]
    it "FR-SCH-009 allocates up to the reference day before the end, and as of a day before the end" $ do
        map allocatedThrough <$> traverse (`firstAt` Nothing) [day 2027 6 15, day 2027 12 30]
            `shouldReturn` [day 2027 6 15, day 2027 12 30]
        allocatedThrough <$> firstAt (day 2028 6 30) (Just (day 2027 11 30)) `shouldReturn` day 2027 11 30
