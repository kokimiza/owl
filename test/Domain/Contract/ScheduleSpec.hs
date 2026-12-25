module Domain.Contract.ScheduleSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, DayOfWeek (..), addDays, dayOfWeek)
import Test.Hspec
import Test.QuickCheck

import Domain.Contract.Schedule
import Domain.Shared.Money
import Support.Fixtures


-- | 100 万円を年 3.65%（365 日割りなら 1 日 100 円）で、月末ごとに 4 回。
loan :: FinancingTerms
loan =
    FinancingTerms {
        side = Lent
        , opening = AtInception (day 2027 1 31) (pos 1000000)
        , rates = (day 2027 1 31, 365 / 10000) :| []
        , repayment = LevelPrincipal (pos 250000)
        , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
        , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
        }


counting :: DayCount -> FinancingTerms
counting count = loan {interest = (interest loan) {dayCount = count}}


inAdvance :: FinancingTerms
inAdvance = loan {interest = (interest loan) {timing = InAdvance}}


weekdays :: BusinessCalendar
weekdays d = Just (dayOfWeek d `notElem` [Saturday, Sunday])


plan :: FinancingTerms -> [Amendment] -> Either [ScheduleError] [PlannedLine]
plan = deriveSchedule weekdays


figures :: PlannedLine -> (LineKey, Day, Integer, Integer, Integer)
figures l = (lineKey l, dueOn l, minor (principal l), minor (interestAmount l), minor (remaining l))


interests :: Either e [PlannedLine] -> Either e [Integer]
interests = fmap (map (minor . interestAmount))


anyTerms :: Gen FinancingTerms
anyTerms = do
    amount <- choose (1, 50000000)
    count <- choose (1, 60)
    rate <- (/ 10000) . fromInteger <$> choose (0, 1500)
    method <-
        oneof
            [ LevelPayment . pos <$> choose (1, amount * 2)
            , LevelPrincipal . pos <$> choose (1, amount)
            , pure Bullet
            ]
    start <- (`addDays` day 2026 1 1) <$> choose (0, 1500)
    toFirst <- choose (1, 60)
    holiday <- elements [minBound .. maxBound]
    basis <- elements [minBound .. maxBound]
    count' <-
        oneof
            [ Daily basis <$> elements [minBound .. maxBound] <*> elements [minBound .. maxBound]
            , pure (Monthly basis)
            ]
    InterestConvention _ _ method' <-
        InterestConvention count' InArrears <$> elements [minBound .. maxBound]
    when' <- elements [InArrears, InArrears, InAdvance]
    months <- choose (1, 12)
    pure
        FinancingTerms {
            side = Borrowed
            , opening = AtInception start (pos amount)
            , rates = (start, rate) :| []
            , repayment = method
            , dueDates = DueDateRule (addDays toFirst start) SameDayOfMonth months count holiday
            , interest = InterestConvention count' when' method'
            }


anyAmendment :: FinancingTerms -> Gen Amendment
anyAmendment terms = do
    on <- (`addDays` openingOn (opening terms)) <$> choose (0, 1200)
    oneof
        [ TermsAmended on . ChangeRate . (/ 10000) . fromInteger <$> choose (0, 1500)
        , (\ends -> TermsAmended on (ChangeInterest (Daily OverActualYear ends CountToMovedDate) HalfUp))
            <$> elements [minBound .. maxBound]
        , TermsAmended on . ChangeRepayment . LevelPrincipal . pos <$> choose (1, 5000000)
        , ( \n months ->
                TermsAmended on . ChangeDueDates $
                    (DueDateRule (addDays n on) SameDayOfMonth months 12 NextBusinessDay)
          )
            <$> choose (1, 40)
            <*> choose (1, 6)
        , PrincipalPrepaid on
            <$> (Prepayment . pos <$> choose (1, 5000000) <*> pure KeepPayment <*> elements [minBound .. maxBound])
        ]


spec :: Spec
spec = describe "6.34 契約条件の予定表" $ do
    describe "FR-SCH-002 回ごとの額" $ do
        it "元金均等は、残りの元本に日数を掛けて利息を出す" $
            fmap (map figures) (plan loan [])
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (Installment 2, day 2027 3 31, 250000, 2325, 500000)
                    , (Installment 3, day 2027 4 30, 250000, 1500, 250000)
                    , (Installment 4, day 2027 5 31, 250000, 775, 0)
                    ]
        it "元利均等は、支払額から利息を引いた残りを元本に充て、端数を最終回に寄せる" $
            fmap
                (map figures)
                ( plan
                    (counting (Monthly Over365)) {
                        rates = (day 2027 1 31, 12 / 1000) :| []
                        , repayment = LevelPayment (pos 251000)
                        }
                    []
                )
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 1000, 750000)
                    , (Installment 2, day 2027 3 31, 250250, 750, 499750)
                    , (Installment 3, day 2027 4 30, 250501, 499, 249249)
                    , (Installment 4, day 2027 5 31, 249249, 249, 0)
                    ]
        it "元金一括は、最終回まで利息だけを払う" $
            fmap (map figures) (plan loan {repayment = Bullet} [])
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 0, 2800, 1000000)
                    , (Installment 2, day 2027 3 31, 0, 3100, 1000000)
                    , (Installment 3, day 2027 4 30, 0, 3000, 1000000)
                    , (Installment 4, day 2027 5 31, 1000000, 3100, 0)
                    ]
        it "先払いは、実行日に最初の期間の利息を払い、最終回の利息はない" $
            fmap (map figures) (plan inAdvance [])
                `shouldBe` Right
                    [ (OpeningInterest, day 2027 1 31, 0, 2800, 1000000)
                    , (Installment 1, day 2027 2 28, 250000, 2325, 750000)
                    , (Installment 2, day 2027 3 31, 250000, 1500, 500000)
                    , (Installment 3, day 2027 4 30, 250000, 775, 250000)
                    , (Installment 4, day 2027 5 31, 250000, 0, 0)
                    ]
        it "無利息でも予定表になる" $
            interests (plan loan {rates = (day 2027 1 31, 0) :| []} []) `shouldBe` Right [0, 0, 0, 0]
        it "Int64 を超える元本でも桁があふれない" $
            fmap
                (sum . map (minor . principal))
                (plan loan {opening = AtInception (day 2027 1 31) (pos (10 ^ (30 :: Int)))} [])
                `shouldBe` Right (10 ^ (30 :: Int))
    describe "FR-SCH-001 利息の計算の約束" $ do
        it "両端の日の数え方で、利息が一日分ずつ変わる" $
            [ interests (plan (counting (Daily Over365 ends CountToOriginalDate)) {repayment = Bullet} [])
            | ends <- [ExcludeLastDay, ExcludeFirstDay, IncludeBothDays, ExcludeBothDays]
            ]
                `shouldBe` [ Right [2800, 3100, 3000, 3100]
                           , Right [2800, 3100, 3000, 3100]
                           , Right [2900, 3200, 3100, 3200]
                           , Right [2700, 3000, 2900, 3000]
                           ]
        it "期間の途中の繰上返済では、利息を次に払うなら期間を分けず、その場で払うなら期間を分けて両端を数える" $ do
            let
                -- 3 月は、10 日まで 100 万円、その後は 50 万円
                counted ends whenPaid =
                    interests
                        $ fmap (take 2 . drop 1)
                        $ plan
                            (counting (Daily Over365 ends CountToOriginalDate)) {repayment = Bullet}
                            [PrincipalPrepaid (day 2027 3 10) (Prepayment (pos 500000) KeepPayment whenPaid)]
            map (`counted` PayOnNextDue) [ExcludeLastDay, ExcludeFirstDay, IncludeBothDays, ExcludeBothDays]
                `shouldBe` map Right [[0, 2050], [0, 2050], [0, 2150], [0, 2000]]
            map
                (`counted` PayWithPrepayment)
                [ExcludeLastDay, ExcludeFirstDay, IncludeBothDays, ExcludeBothDays]
                `shouldBe` map Right [[1000, 1050], [1000, 1050], [1100, 1100], [900, 1000]]
        it "うるう年に属する日だけを 366 日で割る" $ do
            let
                overYear basis =
                    (counting (Daily basis ExcludeLastDay CountToOriginalDate)) {
                        opening = AtInception (day 2027 12 22) (pos 1000000)
                        , rates = (day 2027 12 22, 366 / 10000) :| []
                        , repayment = Bullet
                        , dueDates = DueDateRule (day 2028 1 11) SameDayOfMonth 1 1 KeepDueDate
                        }
            -- 2027 年が 10 日、2028 年（うるう年）が 10 日
            interests (plan (overYear OverActualYear) []) `shouldBe` Right [2002]
            interests (plan (overYear Over365) []) `shouldBe` Right [2005]
        it "月割は月の長さによらず、1 か月に満たない日だけを日割にする" $ do
            let
                monthly start =
                    (counting (Monthly Over365)) {
                        opening = AtInception start (pos 1000000)
                        , rates = (start, 365 / 10000) :| []
                        , repayment = Bullet
                        }
            interests (plan (monthly (day 2027 1 31)) []) `shouldBe` Right [3041, 3041, 3041, 3041]
            interests (plan (monthly (day 2027 1 21)) []) `shouldBe` Right [4041, 3041, 3041, 3041]
        it "丸めは回ごとに一度だけ行い、丸め前の値を残す" $
            [ interests
                ( plan
                    ( loan {
                        opening = AtInception (day 2027 1 31) (pos 1005)
                        , repayment = Bullet
                        , interest = (interest loan) {rounding = m}
                        }
                    )
                    []
                )
            | m <- [Down, Up]
            ]
                `shouldBe` [Right [2, 3, 3, 3], Right [3, 4, 4, 4]]
        it "休日の扱いで期日が動き、利息を数える日は約束に従う" $ do
            let
                on holiday moved =
                    (counting (Daily Over365 ExcludeFirstDay moved)) {
                        repayment = Bullet
                        , dueDates = (dueDates loan) {holidayRule = holiday}
                        }
                dates = fmap (map dueOn) . (`plan` [])
            -- 2027-02-28 は日曜日
            fmap (take 1) (dates (on KeepDueDate CountToMovedDate)) `shouldBe` Right [day 2027 2 28]
            fmap (take 1) (dates (on PreviousBusinessDay CountToMovedDate)) `shouldBe` Right [day 2027 2 26]
            fmap (take 1) (dates (on NextBusinessDay CountToMovedDate)) `shouldBe` Right [day 2027 3 1]
            fmap (take 1) (dates (on NextBusinessDayInMonth CountToMovedDate)) `shouldBe` Right [day 2027 2 26]
            fmap (take 2) (interests (plan (on NextBusinessDay CountToMovedDate) []))
                `shouldBe` Right [2900, 3000]
            fmap (take 2) (interests (plan (on NextBusinessDay CountToOriginalDate) []))
                `shouldBe` Right [2800, 3100]
        it "休日か分からない年の期日は、確かでないと示す" $
            [ fmap
                (map dueUncertain)
                (deriveSchedule (const Nothing) loan {dueDates = (dueDates loan) {holidayRule = rule}} [])
            | rule <- [NextBusinessDay, KeepDueDate]
            ]
                `shouldBe` [Right [True, True, True, True], Right [False, False, False, False]]
        it "31 日の期日は、短い月だけ月末になり、次の月は 31 日に戻る" $
            fmap
                (map dueOn)
                ( plan
                    loan {
                        opening = AtInception (day 2027 1 1) (pos 1000000)
                        , rates = (day 2027 1 1, 0) :| []
                        , dueDates = DueDateRule (day 2027 1 31) SameDayOfMonth 1 3 KeepDueDate
                        }
                    []
                )
                `shouldBe` Right [day 2027 1 31, day 2027 2 28, day 2027 3 31]
    describe "FR-SCH-005 条件の変更と繰上返済" $ do
        it "期間の途中の利率の変更は、適用開始日から新しい利率で数える" $
            interests (plan loan {repayment = Bullet} [TermsAmended (day 2027 3 11) (ChangeRate (730 / 10000))])
                -- 3 月は 10 日が 100 円、21 日が 200 円
                `shouldBe` Right [2800, 5200, 6000, 6200]
        it "利息の約束の変更は、適用開始日以後に始まる期間から使い、途中の期間は元の約束で数え終える" $ do
            let
                bothEnds = ChangeInterest (Daily Over365 IncludeBothDays CountToOriginalDate) Down
                changedOn on terms = interests (plan terms {repayment = Bullet} [TermsAmended on bothEnds])
            interests (plan loan {repayment = Bullet} []) `shouldBe` Right [2800, 3100, 3000, 3100]
            changedOn (day 2027 3 10) loan `shouldBe` Right [2800, 3100, 3100, 3200]
            changedOn (day 2027 3 31) loan `shouldBe` Right [2800, 3100, 3100, 3200]
            changedOn (day 2027 4 1) loan `shouldBe` Right [2800, 3100, 3000, 3200]
            -- 先払いでは、期日に払う利息が、その日から始まる期間のもの
            changedOn (day 2027 3 31) inAdvance `shouldBe` Right [2800, 3100, 3100, 3200, 0]
        it "繰上返済で毎回の額を保つと、回数が減る" $
            fmap
                (map figures)
                (plan loan [PrincipalPrepaid (day 2027 2 28) (Prepayment (pos 500000) KeepPayment PayOnNextDue)])
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 2 28, 500000, 0, 250000)
                    , (Installment 2, day 2027 3 31, 250000, 775, 0)
                    ]
        it "繰上返済で毎回の額を減らすと、回数は変わらない" $
            fmap
                (map figures)
                ( plan
                    loan
                    [ PrincipalPrepaid (day 2027 2 28) (Prepayment (pos 300000) (ReducePayment (pos 150000)) PayOnNextDue)
                    ]
                )
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 2 28, 300000, 0, 450000)
                    , (Installment 2, day 2027 3 31, 150000, 1395, 300000)
                    , (Installment 3, day 2027 4 30, 150000, 900, 150000)
                    , (Installment 4, day 2027 5 31, 150000, 465, 0)
                    ]
        it "期間の途中の繰上返済は、その日までの利息をいつ払うかを約束に従って分ける" $ do
            let
                prepaid whenPaid =
                    fmap
                        (map figures . take 3)
                        (plan loan [PrincipalPrepaid (day 2027 3 10) (Prepayment (pos 250000) KeepPayment whenPaid)])
            prepaid PayWithPrepayment
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 3 10, 250000, 750, 500000)
                    , (Installment 2, day 2027 3 31, 250000, 1050, 250000)
                    ]
            prepaid PayOnNextDue
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 3 10, 250000, 0, 500000)
                    , (Installment 2, day 2027 3 31, 250000, 1800, 250000)
                    ]
        it "全額の繰上返済で予定は終わる" $
            fmap
                (map figures)
                (plan loan [PrincipalPrepaid (day 2027 2 28) (Prepayment (pos 750000) KeepPayment PayWithPrepayment)])
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 2 28, 750000, 0, 0)
                    ]
        it "期間の途中で全額を返すと、次の期日がないので利息も同時に払う" $
            fmap
                (map figures)
                (plan loan [PrincipalPrepaid (day 2027 3 10) (Prepayment (pos 750000) KeepPayment PayOnNextDue)])
                `shouldBe` Right
                    [ (Installment 1, day 2027 2 28, 250000, 2800, 750000)
                    , (PrepaymentLine 1, day 2027 3 10, 750000, 750, 0)
                    ]
        it "期日を二度置き換えても、番号は重ならない" $
            fmap
                (map lineKey)
                ( plan
                    loan
                    [ TermsAmended
                        (day 2027 3 1)
                        (ChangeDueDates (DueDateRule (day 2027 6 15) SameDayOfMonth 3 2 KeepDueDate))
                    , TermsAmended
                        (day 2027 7 1)
                        (ChangeDueDates (DueDateRule (day 2027 8 15) SameDayOfMonth 1 2 KeepDueDate))
                    ]
                )
                `shouldBe` Right [Installment 1, Installment 5, Installment 7, Installment 8]
        it "期日を置き換えても、なくなった回の番号を使い回さない" $
            fmap
                (map lineKey)
                ( plan
                    loan
                    [ TermsAmended
                        (day 2027 3 1)
                        (ChangeDueDates (DueDateRule (day 2027 6 15) SameDayOfMonth 3 2 KeepDueDate))
                    ]
                )
                `shouldBe` Right [Installment 1, Installment 5, Installment 6]
        it "先払いの繰上返済は、期日にだけ受け付け、次の期間の利息を減らす" $ do
            fmap
                (map figures . take 3)
                (plan inAdvance [PrincipalPrepaid (day 2027 2 28) (Prepayment (pos 250000) KeepPayment PayOnNextDue)])
                `shouldBe` Right
                    [ (OpeningInterest, day 2027 1 31, 0, 2800, 1000000)
                    , (PrepaymentLine 1, day 2027 2 28, 250000, 0, 750000)
                    , (Installment 1, day 2027 2 28, 250000, 1550, 500000)
                    ]
            plan inAdvance [PrincipalPrepaid (day 2027 3 10) (Prepayment (pos 250000) KeepPayment PayOnNextDue)]
                `shouldRejectWith` AdvanceInterestAlreadyPaid (day 2027 3 10)
            plan inAdvance [TermsAmended (day 2027 3 10) (ChangeRate 0)]
                `shouldRejectWith` AdvanceInterestAlreadyPaid (day 2027 3 10)
    describe "FR-SCH-001 受け付けない条件" $ do
        let
            level amount = loan {repayment = LevelPayment (pos amount)}
        it "PS4 支払額が利息以下で元本が減らない条件を拒否する（境界）" $ do
            plan (level 2800) [] `shouldRejectWith` PrincipalNotReduced (Installment 1)
            shouldAccept (plan (level 4000) [])
        it "PS4 利率の変更で元本が減らなくなる変更を拒否する" $
            plan (level 4000) [TermsAmended (day 2027 3 1) (ChangeRate (1 / 10))]
                `shouldRejectWith` PrincipalNotReduced (Installment 2)
        it "条件の誤りを拒否する" $
            for_
                [ (loan {rates = (day 2027 1 31, -1 / 100) :| []}, NegativeRate (day 2027 1 31))
                , (loan {rates = (day 2027 2 1, 0) :| []}, NoRateAtOpening)
                , (loan {rates = (day 2027 1 31, 0) :| [(day 2027 1 31, 1 / 100)]}, RatesNotInOrder)
                , (loan {dueDates = (dueDates loan) {cycleInMonths = 0}}, InvalidCycle 0)
                , (loan {dueDates = (dueDates loan) {numberOfDues = 0}}, InvalidNumberOfDues 0)
                , (loan {dueDates = (dueDates loan) {numberOfDues = 1201}}, InvalidNumberOfDues 1201)
                , (loan {dueDates = (dueDates loan) {firstDueOn = day 2027 1 31}}, FirstDueNotAfterOpening)
                ,
                    ( loan {dueDates = (dueDates loan) {firstDueOn = day 2027 2 27}}
                    , FirstDueNotAtMonthEnd (day 2027 2 27)
                    )
                , (inAdvance {repayment = LevelPayment (pos 260000)}, LevelPaymentInAdvance)
                ]
                \(terms, expected) -> plan terms [] `shouldRejectWith` expected
        it "変更の誤りを拒否する" $ do
            let
                prepay amount effect = Prepayment (pos amount) effect PayOnNextDue
            for_
                [ ([TermsAmended (day 2027 1 30) (ChangeRate 0)], AmendmentBeforeOpening (day 2027 1 30))
                ,
                    ( [TermsAmended (day 2027 4 1) (ChangeRate 0), TermsAmended (day 2027 3 1) (ChangeRate 0)]
                    , AmendmentOutOfOrder (day 2027 3 1)
                    )
                , ([TermsAmended (day 2027 3 1) (ChangeRate (-1))], NegativeRate (day 2027 3 1))
                ,
                    ( [PrincipalPrepaid (day 2027 2 28) (prepay 750001 KeepPayment)]
                    , PrepaymentExceedsPrincipal (day 2027 2 28) (yen 750000)
                    )
                , ([PrincipalPrepaid (day 2027 6 1) (prepay 1 KeepPayment)], NothingLeftToAmend (day 2027 6 1))
                ,
                    ( [TermsAmended (day 2027 3 1) (ChangeDueDates (dueDates loan))]
                    , NewDueBeforeAmendment (day 2027 2 28)
                    )
                ]
                \(changes, expected) -> plan loan changes `shouldRejectWith` expected
            -- 2027-03-13 は土曜日で、前営業日は適用開始日より前になる
            plan
                loan
                [ TermsAmended
                    (day 2027 3 13)
                    (ChangeDueDates (DueDateRule (day 2027 3 13) SameDayOfMonth 1 2 PreviousBusinessDay))
                ]
                `shouldRejectWith` NewDueBeforeAmendment (day 2027 3 12)
            plan loan {repayment = Bullet} [PrincipalPrepaid (day 2027 2 28) (prepay 1 (ReducePayment (pos 1)))]
                `shouldRejectWith` NoPaymentToReduce (day 2027 2 28)
    describe "性質" $ do
        it "PS1 元本の合計は当初の元本に等しく、残りは負にならず、最終回で 0 になる" $
            checkCoverage $
                forAll anyTerms \terms -> forAll (anyAmendment terms) \amendment ->
                    let
                        derived = plan terms [amendment]
                    in
                        cover 25 (either (const False) (const True) derived) "accepted" $
                            cover 10 (either (const True) (const False) derived) "rejected" $
                                case derived of
                                    Left _ -> property True
                                    Right ls ->
                                        let
                                            start = minor (openingAmount (opening terms))
                                            balances = drop 1 (scanl (-) start (map (minor . principal) ls))
                                        in
                                            conjoin
                                                [ map (minor . remaining) ls === balances
                                                , property (all (>= 0) balances)
                                                , take 1 (reverse balances) === [0]
                                                ]
        it "PS2 利息は、示した根拠から計算し直した値に等しい" $
            forAll anyTerms \terms -> forAll (anyAmendment terms) \amendment ->
                case plan terms [amendment] of
                    Left _ -> property Discard
                    Right ls ->
                        conjoin
                            [ (minor (interestAmount l), roundingResult (calculation l))
                                === calculateRounding
                                    (method (roundingResult (calculation l)))
                                    ( sum
                                        [ toRational (minor (segmentPrincipal s)) * segmentRate s * yearFraction s
                                        | s <- segments (calculation l)
                                        ]
                                    )
                            | l <- ls
                            ]
        it "PS3 適用開始日より前の回を変えない" $
            checkCoverage $
                forAll anyTerms \terms -> forAll (anyAmendment terms) \amendment ->
                    case (plan terms [], plan terms [amendment]) of
                        (Right old, Right new) ->
                            let
                                past = takeWhile ((< effectiveOn amendment) . dueOn)
                            in
                                cover 30 (not (null (past old))) "has earlier lines" $ past new === past old
                        _ -> property Discard
