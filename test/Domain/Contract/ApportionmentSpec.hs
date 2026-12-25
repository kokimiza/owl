-- | 前払・前受の期間配分（FR-SCH-008、PS7、設計書 6.34.4）。
module Domain.Contract.ApportionmentSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip, diffDays)
import Test.Hspec
import Test.QuickCheck hiding (reason, total)

import Domain.Contract.Apportionment
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Money
import Support.Fixtures


range :: Day -> Day -> DateRange
range from to = assured (mkDateRange from to)


-- | 年払いの保険料 12 万円を、4 月から翌年 3 月まで月割にする。
premium :: ApportionmentTerms
premium =
    ApportionmentTerms
        PaidInAdvance
        (pos 120000)
        (range (day 2027 4 1) (day 2028 3 31))
        ByCalendarMonth
        Down


running :: ApportionmentTerms -> Apportionment
running terms = Apportionment 1 terms Apportioning


figures :: Apportionment -> [(Day, Integer, Integer)]
figures a = [(lineThrough l, minor (lineAllocated l), minor (lineUnexpired l)) | l <- apportionedLines a]


-- | 記録できる条件だけを作る。月割は、方法に合う期間にする。
anyTerms :: Gen ApportionmentTerms
anyTerms = do
    total <- pos <$> choose (1, 10 ^ (13 :: Int))
    start <- (`addDays` day 2024 1 1) <$> choose (0, 1500)
    months <- choose (1, 60)
    days <- choose (0, 1500)
    rounding <- elements [minBound .. maxBound]
    chosenSide <- elements [minBound .. maxBound]
    first <- elements [minBound .. maxBound]
    let
        atMonthStart = addDays 1 (addGregorianMonthsClip 0 (day 2023 12 31))
        aligned = addGregorianMonthsClip (diffDays start (day 2024 1 1) `mod` 40) atMonthStart
        whole from = range from (addDays (-1) (addGregorianMonthsClip months from))
        -- 1 日と、月の長さで日が動く 29 日以後を避ける
        middle = addDays (2 + diffDays start (day 2024 1 1) `mod` 26) aligned
    (period, basis) <-
        elements
            [ (range start (addDays days start), ByDay)
            , (whole aligned, ByCalendarMonth)
            , (whole middle, ByContractMonth first)
            ]
    pure (ApportionmentTerms chosenSide total period basis rounding)


spec :: Spec
spec = describe "Domain.Contract.Apportionment（6.34.4）" $ do
    describe "PS7 FR-SCH-008 配分額と未経過の残額" $ do
        it "spreads a yearly premium over twelve months, and nothing is left at the end" $ do
            validateApportionment premium `shouldBe` []
            figures (running premium)
                `shouldBe` [ (end, 10000, 120000 - 10000 * n)
                           | (n, end) <-
                                zip [1 ..] (map (\n -> addDays (-1) (addGregorianMonthsClip n (day 2027 4 1))) [1 .. 12])
                           ]
        it "rounds the amount allocated so far once, so the remainder does not pile up in the last month" $ do
            let
                shown rounding =
                    [ n
                    | (_, n, _) <-
                        figures (running premium {apportionedTotal = pos 100, apportionmentRounding = rounding})
                    ]
            shown Down `shouldBe` [8, 8, 9, 8, 8, 9, 8, 8, 9, 8, 8, 9]
            shown Up `shouldBe` [9, 8, 8, 9, 8, 8, 9, 8, 8, 9, 8, 8]
        it "counts the days, including the leap day and both ends of the period" $ do
            let
                terms =
                    premium {
                        apportionedTotal = pos 366
                        , servicePeriod = range (day 2028 1 31) (day 2029 1 30)
                        , apportionmentBasis = ByDay
                        }
            take 3 (figures (running terms))
                `shouldBe` [(day 2028 1 31, 1, 365), (day 2028 2 29, 29, 336), (day 2028 3 31, 31, 305)]
            last' (figures (running terms)) `shouldBe` Just (day 2029 1 30, 30, 0)
        it "takes the month the period starts in from the choice, not from the dates" $ do
            let
                terms first =
                    premium {
                        servicePeriod = range (day 2027 6 15) (day 2028 6 14)
                        , apportionmentBasis = ByContractMonth first
                        }
            fmap (\(d, _, _) -> d) (figures (running (terms CountFirstMonth)))
                `shouldBe` [addDays (-1) (addGregorianMonthsClip n (day 2027 6 1)) | n <- [1 .. 12]]
            fmap (\(d, _, _) -> d) (figures (running (terms SkipFirstMonth)))
                `shouldBe` [addDays (-1) (addGregorianMonthsClip n (day 2027 7 1)) | n <- [1 .. 12]]
        it "allocates a month only when it is over" $ do
            unexpiredAmount premium (day 2027 3 31) `shouldBe` yen 120000
            unexpiredAmount premium (day 2027 4 29) `shouldBe` yen 120000
            unexpiredAmount premium (day 2027 4 30) `shouldBe` yen 110000
            unexpiredAmount premium (day 2030 1 1) `shouldBe` yen 0
        it "keeps the figure before rounding and the share it came from" $ do
            let
                (share, figure) = allocatedBy premium {apportionedTotal = pos 100} (day 2027 5 31)
            share `shouldBe` AllocationShare 2 12
            exact figure `shouldBe` 50 / 3
            (rounded figure, method figure) `shouldBe` (16, Down)
        it "adds up to the total whatever the terms, and never goes below zero or back" $
            checkCoverage . forAll anyTerms $ \terms ->
                let
                    shown = figures (running terms)
                    total = minor (toMoney (apportionedTotal terms))
                    left = [r | (_, _, r) <- shown]
                in
                    cover 20 (apportionmentBasis terms == ByDay) "by day"
                        . cover 20 (apportionmentBasis terms == ByCalendarMonth) "by calendar month"
                        . cover 5 (apportionmentBasis terms == ByContractMonth SkipFirstMonth) "from the next month"
                        $ conjoin
                            [ validateApportionment terms === []
                            , sum [n | (_, n, _) <- shown] === total
                            , property (all (>= 0) [n | (_, n, _) <- shown])
                            , last' left === Just 0
                            , property (and (zipWith (>=) left (drop 1 left)))
                            ]
        it "splits the total into allocated and unexpired on any day" $
            forAll ((,) <$> anyTerms <*> choose (-50, 3500)) $ \(terms, n) ->
                let
                    on = addDays n (rangeStart (servicePeriod terms))
                in
                    rounded (snd (allocatedBy terms on)) + minor (unexpiredAmount terms on)
                        === minor (toMoney (apportionedTotal terms))
    describe "FR-SCH-008 方法に合わない期間" $ do
        it "refuses calendar months when the period starts or ends inside a month" $
            for_ [range (day 2027 4 2) (day 2028 3 31), range (day 2027 4 1) (day 2028 3 30)] $ \period ->
                validateApportionment premium {servicePeriod = period} `shouldBe` [NotWholeCalendarMonths]
        it "refuses contract months when the period is not a whole number of months" $ do
            let
                check period =
                    validateApportionment
                        premium {servicePeriod = period, apportionmentBasis = ByContractMonth CountFirstMonth}
            check (range (day 2027 6 15) (day 2028 6 14)) `shouldBe` []
            check (range (day 2027 6 15) (day 2028 6 15)) `shouldBe` [NotWholeContractMonths]
            check (range (day 2027 6 15) (day 2027 6 20)) `shouldBe` [NotWholeContractMonths]
            check (range (day 2027 4 1) (day 2028 3 31)) `shouldBe` [StartsOnFirstOfMonth]
    describe "FR-SCH-008 途中の解約" $ do
        it "keeps what was left and what was refunded as separate amounts" $ do
            ended <-
                expectRight "the end" (endApportionment (day 2027 10 1) (yen 45000) (reason "解約") (running premium))
            residualAtEnd ended `shouldBe` Just (yen 60000, yen 45000)
            figures ended `shouldBe` take 6 (figures (running premium))
            apportionmentBalance (day 2027 9 30) ended `shouldBe` yen 60000
            apportionmentBalance (day 2027 10 1) ended `shouldBe` yen 0
        it "does not count a month that ended early as a whole month" $ do
            ended <-
                expectRight "the end" (endApportionment (day 2027 10 15) (yen 0) (reason "解約") (running premium))
            residualAtEnd ended `shouldBe` Just (yen 60000, yen 0)
        it "leaves everything when it ends before it starts serving" $ do
            ended <-
                expectRight
                    "the end"
                    (endApportionment (day 2027 4 1) (yen 120000) (reason "取りやめ") (running premium))
            residualAtEnd ended `shouldBe` Just (yen 120000, yen 120000)
            figures ended `shouldBe` []
        it "refuses a day outside the period, a refund above the total, and a second end" $ do
            let
                end on refund = endApportionment on refund (reason "解約")
            end (rangeStart (servicePeriod premium)) (yen 0) (running premium) `shouldSatisfy` isRight'
            end (rangeEnd (servicePeriod premium)) (yen 0) (running premium) `shouldSatisfy` isRight'
            end (day 2027 3 31) (yen 0) (running premium) `shouldBe` Left [EndOutsidePeriod (day 2027 3 31)]
            end (day 2028 4 1) (yen 120001) (running premium)
                `shouldBe` Left [EndOutsidePeriod (day 2028 4 1), InvalidRefund (yen 120001)]
            end (day 2027 5 1) (yen (-1)) (running premium) `shouldBe` Left [InvalidRefund (yen (-1))]
            ended <- expectRight "the end" (end (day 2027 10 1) (yen 0) (running premium))
            end (day 2027 11 1) (yen 0) ended `shouldBe` Left [ApportionmentNotRunning 1]
        it "drops a retracted record from the balance, and retracts it once" $ do
            retracted <- expectRight "the retraction" (retractApportionment (reason "二重登録") (running premium))
            figures retracted `shouldBe` []
            apportionmentBalance (day 2027 4 1) retracted `shouldBe` yen 0
            retractApportionment (reason "もう一度") retracted `shouldBe` Left [ApportionmentNotRunning 1]
    where
        isRight' = either (const False) (const True)


last' :: [a] -> Maybe a
last' = foldl' (const Just) Nothing
