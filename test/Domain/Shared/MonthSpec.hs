module Domain.Shared.MonthSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Domain.Management.Tags
import Domain.Shared.Month
import Support.Fixtures (expectJust)


spec :: Spec
spec = do
    describe "month boundaries" $ do
        it "ends February by the leap year, and December in its own year" $ do
            monthEnd (fromGregorian 2027 2 1) `shouldBe` fromGregorian 2027 2 28
            monthEnd (fromGregorian 2028 2 29) `shouldBe` fromGregorian 2028 2 29
            monthEnd (fromGregorian 2027 12 31) `shouldBe` fromGregorian 2027 12 31
            monthStart (fromGregorian 2027 12 31) `shouldBe` fromGregorian 2027 12 1
        it "tells the first and the last day of a month" $ do
            map isMonthEnd [fromGregorian 2028 2 28, fromGregorian 2028 2 29] `shouldBe` [False, True]
            map isMonthStart [fromGregorian 2028 3 1, fromGregorian 2028 3 2] `shouldBe` [True, False]
        it "numbers the months without a gap across the year" $
            monthIndex (fromGregorian 2028 1 1) - monthIndex (fromGregorian 2027 12 31) `shouldBe` 1
        it "counts within a year up to the same day of the next year, and to February 28 from a leap day" $ do
            withinYearOf (fromGregorian 2027 3 31) `shouldBe` fromGregorian 2028 3 31
            withinYearOf (fromGregorian 2028 2 29) `shouldBe` fromGregorian 2029 2 28
    describe "period keys" $ do
        it "covers its month" $ do
            february <- expectJust "a month" (mkPeriodKey 2028 2)
            (periodKeyStart february, periodKeyEnd february)
                `shouldBe` (fromGregorian 2028 2 1, fromGregorian 2028 2 29)
        it "moves across the year in both directions" $ do
            november <- expectJust "a month" (mkPeriodKey 2027 11)
            january <- expectJust "a month" (mkPeriodKey 2028 1)
            shiftPeriodKey 2 november `shouldBe` january
            shiftPeriodKey (-2) january `shouldBe` november
            shiftPeriodKey 0 january `shouldBe` january
            shiftPeriodKey (-14) january `shouldBe` periodKeyOfDay (fromGregorian 2026 11 30)
