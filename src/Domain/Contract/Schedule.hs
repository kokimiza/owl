{- | 契約条件から返済の予定表を導く（設計書 6.34, FR-SCH-001・002・005）。

予定表は保存せず、条件とその変更から毎回計算する。今日の日付も入出金も受け取らない。
契約書から読み取れない約束は既定値で補わず、型で区別して選ばせる。
予定の額は契約上の額で、会計基準による測定額ではない。
-}
module Domain.Contract.Schedule
    ( FinancingSide (..)
    , FinancingTerms (..)
    , OpeningPrincipal (..)
    , openingOn
    , openingAmount
    , RateHistory
    , RepaymentMethod (..)
    , DueDateRule (..)
    , DueDay (..)
    , HolidayRule (..)
    , InterestConvention (..)
    , DayCount (..)
    , DailyBasis (..)
    , BoundaryDays (..)
    , MovedDates (..)
    , InterestTiming (..)
    , PrepaymentInterest (..)
    , Amendment (..)
    , TermsChange (..)
    , PrepaymentEffect (..)
    , BusinessCalendar
    , LineKey (..)
    , PlannedLine (..)
    , LineCalculation (..)
    , InterestSegment (..)
    , yearFraction
    , ScheduleError (..)
    , deriveSchedule
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , diffDays
    , fromGregorian
    , gregorianMonthLength
    , isLeapYear
    , toGregorian
    )
import GHC.Generics (Generic)

import Domain.Shared.Money
import Domain.Shared.Validation (Validation, check, ok, toEither)


-- | 貸したのか、借りたのか。計算は同じで、仕訳の向きだけが変わる。
data FinancingSide = Lent | Borrowed
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data FinancingTerms = FinancingTerms {
    side :: FinancingSide
    , opening :: OpeningPrincipal
    , rates :: RateHistory
    , repayment :: RepaymentMethod
    , dueDates :: DueDateRule
    , interest :: InterestConvention
    }
    deriving stock (Data, Eq, Generic, Show)


data OpeningPrincipal
    = -- | 実行日と当初の元本
      AtInception Day Positive
    | -- | 途中からの登録。この日より前の回は記録がない
      CarriedIn Day Positive
    deriving stock (Data, Eq, Generic, Show)


openingOn :: OpeningPrincipal -> Day
openingOn = \case
    AtInception day _ -> day
    CarriedIn day _ -> day


openingAmount :: OpeningPrincipal -> Money
openingAmount = \case
    AtInception _ amount -> toMoney amount
    CarriedIn _ amount -> toMoney amount


-- | 適用開始日と年利率（3% は 3/100）。日付の昇順。
type RateHistory = NonEmpty (Day, Rational)


-- | どの方法でも、最終回は残りの元本をすべて返す。
data RepaymentMethod
    = -- | 元利均等。毎回の支払額
      LevelPayment Positive
    | -- | 元金均等。毎回の元本
      LevelPrincipal Positive
    | -- | 利息だけを払い、元本は最終回
      Bullet
    deriving stock (Data, Eq, Generic, Show)


data DueDateRule = DueDateRule {
    firstDueOn :: Day
    , dueDay :: DueDay
    , cycleInMonths :: Int
    , numberOfDues :: Int
    , holidayRule :: HolidayRule
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 2 月 28 日が「28 日」なのか「月末」なのかは日付から分からないので、選ばせる。
data DueDay = SameDayOfMonth | EndOfMonth
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data HolidayRule
    = KeepDueDate
    | PreviousBusinessDay
    | NextBusinessDay
    | -- | 翌営業日。ただし月をまたぐなら前営業日
      NextBusinessDayInMonth
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data InterestConvention = InterestConvention {
    dayCount :: DayCount
    , timing :: InterestTiming
    , rounding :: RoundingMethod
    }
    deriving stock (Data, Eq, Generic, Show)


data DayCount
    = Daily DailyBasis BoundaryDays MovedDates
    | -- | 月割。1 か月に満たない日だけを、示した基準の日割で数える
      Monthly DailyBasis
    deriving stock (Data, Eq, Generic, Show)


data DailyBasis
    = -- | 常に 365 日で割る
      Over365
    | -- | うるう年に属する日は 366 日で割る
      OverActualYear
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 利息の期間の両端の日の数え方。
data BoundaryDays
    = -- | 片端：初日を数えない
      ExcludeFirstDay
    | -- | 片端：最終日を数えない
      ExcludeLastDay
    | -- | 両端：実行日と返済日の両方を数え、途中の期日は一度だけ数える
      IncludeBothOnce
    | -- | 両端：期間ごとに両端を数える（途中の期日は二度数える）
      IncludeBothEachPeriod
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 期日が休日で動いたとき、利息をどの日まで数えるか。
data MovedDates = CountToMovedDate | CountToOriginalDate
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data InterestTiming = InArrears | InAdvance
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 条件の変更。記録した順で、適用開始日は後戻りしない。
data Amendment = Amendment {effectiveOn :: Day, change :: TermsChange}
    deriving stock (Data, Eq, Generic, Show)


data TermsChange
    = ChangeRate Rational
    | ChangeRepayment RepaymentMethod
    | -- | 適用開始日以後の回を、新しい期日の列に置き換える
      ChangeDueDates DueDateRule
    | Prepay Positive PrepaymentEffect PrepaymentInterest
    deriving stock (Data, Eq, Generic, Show)


data PrepaymentEffect
    = -- | 毎回の額を保つ（期間が短くなる）
      KeepPayment
    | -- | 毎回の額を、合意した新しい額に減らす
      ReducePayment Positive
    deriving stock (Data, Eq, Generic, Show)


-- | 繰上返済の日までに発生した利息を、いつ払うか。
data PrepaymentInterest = PayWithPrepayment | PayOnNextDue
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 営業日か。分からない日（祝日データの範囲外）は 'Nothing'。
type BusinessCalendar = Day -> Maybe Bool


{- | 回の識別。期日は動くので使わない。
期日の列を置き換えても、なくなった回の番号は使い回さない。
-}
data LineKey
    = -- | 先払いの利息のうち、実行日に払う分
      OpeningInterest
    | Installment Int
    | -- | 何件目の条件の変更による繰上返済か
      Prepayment Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data PlannedLine = PlannedLine {
    lineKey :: LineKey
    , dueOn :: Day
    , dueUncertain :: Bool
    -- ^ 休日かどうか分からない日があり、期日が動くかもしれない
    , principal :: Money
    , interestAmount :: Money
    , remaining :: Money
    , calculation :: LineCalculation
    }
    deriving stock (Data, Eq, Generic, Show)


data LineCalculation = LineCalculation {
    segments :: [InterestSegment]
    , roundingResult :: RoundingResult
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 元本と利率が同じ区間。
data InterestSegment = InterestSegment {
    segmentPrincipal :: Money
    , segmentRate :: Rational
    , segmentBasis :: DailyBasis
    , segmentMonths :: Int
    , segmentDays :: Integer
    -- ^ 平年に属する日数
    , segmentLeapDays :: Integer
    -- ^ うるう年に属する日数
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 区間の長さ（年）。
yearFraction :: InterestSegment -> Rational
yearFraction segment = toRational (segmentMonths segment) / 12 + days
    where
        ordinary = toRational (segmentDays segment)
        leap = toRational (segmentLeapDays segment)
        days = case segmentBasis segment of
            Over365 -> (ordinary + leap) / 365
            OverActualYear -> ordinary / 365 + leap / 366


data ScheduleError
    = NegativeRate Day
    | RatesNotInOrder
    | -- | 元本の始まりの日に適用する利率がない
      NoRateAtOpening
    | InvalidCycle Int
    | InvalidNumberOfDues Int
    | FirstDueNotAfterOpening
    | FirstDueNotAtMonthEnd Day
    | -- | 先払いの元利均等は、計算の約束が決まらないので扱わない
      LevelPaymentInAdvance
    | AmendmentBeforeOpening Day
    | AmendmentOutOfOrder Day
    | NewDueBeforeAmendment Day
    | -- | 先払いの利息を払った期間の途中の変更は、戻し利息の約束が要る
      AdvanceInterestAlreadyPaid Day
    | PrepaymentExceedsPrincipal Day Money
    | -- | 元本の一括返済には、減らす毎回の額がない
      NoPaymentToReduce Day
    | -- | すべて返した後の変更
      NothingLeftToAmend Day
    | -- | 支払額が利息以下で、元本が減らない
      PrincipalNotReduced LineKey
    deriving stock (Data, Eq, Generic, Show)


-- | 予定表を導く。元本の合計は当初の元本に等しく、最終回の残りは 0（PS1）。
deriveSchedule
    :: BusinessCalendar -> FinancingTerms -> [Amendment] -> Either [ScheduleError] [PlannedLine]
deriveSchedule calendar terms amendments = do
    toEither (validateTerms calendar terms *> validateAmendments terms amendments)
    let
        dues = duesFrom calendar 1 (dueDates terms)
        start =
            Progress {
                balance = minor (openingAmount (opening terms))
                , accruedTo = openingOn (opening terms)
                , startOfAccrual = OpeningDay
                , carried = []
                , knownRates = toList (rates terms)
                , method' = repayment terms
                , months = dueDates terms
                , upcoming = dues
                , nextNumber = 1 + numberOfDues (dueDates terms)
                }
        numbered = zip [1 ..] amendments
    either (Left . pure) Right case (timing (interest terms), dues) of
        (InAdvance, firstDue : _) ->
            let
                (line, after) = interestAhead terms OpeningInterest (openingOn (opening terms), False) 0 firstDue start
            in
                (line :) <$> planFrom calendar terms after numbered
        _ -> planFrom calendar terms start numbered


-- | 期日の列の一つ。
data Due = Due {
    dueNumber :: Int
    , originalDate :: Day
    , movedDate :: Day
    , uncertain :: Bool
    }


-- | 次に数える利息の期間が、どこから始まるか。両端を数える約束で、最初の日を数えるかが変わる。
data StartOfAccrual = OpeningDay | PeriodStart | WithinPeriod
    deriving stock Eq


-- | ある時点までの計算の途中の値。
data Progress = Progress {
    balance :: Integer
    , accruedTo :: Day
    , startOfAccrual :: StartOfAccrual
    , carried :: [InterestSegment]
    -- ^ 次の期日に払う、期間の途中までの利息
    , knownRates :: [(Day, Rational)]
    , method' :: RepaymentMethod
    , months :: DueDateRule
    -- ^ 月割の区切りになる期日の規則
    , upcoming :: [Due]
    , nextNumber :: Int
    }


-- | 期日と条件の変更を、日付の順に一つずつ反映する。
planFrom
    :: BusinessCalendar
    -> FinancingTerms
    -> Progress
    -> [(Int, Amendment)]
    -> Either ScheduleError [PlannedLine]
planFrom calendar terms = go
    where
        go now pending = case (upcoming now, pending) of
            _ | balance now == 0 -> case pending of
                [] -> Right []
                (_, late) : _ -> Left (NothingLeftToAmend (effectiveOn late))
            ([], _) -> Right []
            (due : _, (number, amendment) : rest)
                | effectiveOn amendment < movedDate due
                    || (effectiveOn amendment == movedDate due && comesBeforeLine (change amendment)) -> do
                    (made, after) <- amend calendar terms number amendment due now
                    (made <>) <$> go after rest
            (due : later, _) -> do
                (line, after) <- installment terms due later now
                (line :) <$> go after pending
        -- 条件の変更はその日の回から効く。繰上返済は、その日の回を払った後の元本に充てる。
        -- 先払いでは、その日の回で次の期間の利息を払うので、先に充てる
        comesBeforeLine = \case
            Prepay {} -> timing (interest terms) == InAdvance
            _ -> True


installment
    :: FinancingTerms -> Due -> [Due] -> Progress -> Either ScheduleError (PlannedLine, Progress)
installment terms due later now = case timing (interest terms) of
    InArrears -> do
        let
            parts = carried now <> accrue terms (accrualDate terms due) now
            (charged, figure) = roundInterest terms parts
        repaid <- principalPart charged
        let
            left = balance now - repaid
        Right
            ( line repaid charged left (LineCalculation parts figure)
            , now {
                balance = left
                , accruedTo = accrualDate terms due
                , startOfAccrual = PeriodStart
                , carried = []
                , upcoming = later
                }
            )
    InAdvance -> do
        repaid <- principalPart 0
        let
            after =
                now {
                    balance = balance now - repaid
                    , accruedTo = accrualDate terms due
                    , startOfAccrual = PeriodStart
                    , upcoming = later
                    }
        Right case later of
            next : _ -> interestAhead terms key (movedDate due, uncertain due) repaid next after
            [] -> (line repaid 0 0 (LineCalculation [] (snd (roundInterest terms []))), after)
    where
        key = Installment (dueNumber due)
        money = Money (currency (openingAmount (opening terms)))
        line repaid charged left = PlannedLine key (movedDate due) (uncertain due) (money repaid) (money charged) (money left)
        principalPart charged = case method' now of
            _ | null later -> Right (balance now)
            Bullet -> Right 0
            LevelPrincipal each -> Right (min (balance now) (minor (toMoney each)))
            LevelPayment each
                | balance now + charged <= payment -> Right (balance now)
                | payment <= charged -> Left (PrincipalNotReduced key)
                | otherwise -> Right (payment - charged)
                where
                    payment = minor (toMoney each)


-- | 次の期日までの利息を先に払う回。
interestAhead
    :: FinancingTerms -> LineKey -> (Day, Bool) -> Integer -> Due -> Progress -> (PlannedLine, Progress)
interestAhead terms key (day, unsure) repaid next now =
    ( PlannedLine
        key
        day
        unsure
        (money repaid)
        (money charged)
        (money (balance now))
        (LineCalculation parts figure)
    , now
    )
    where
        money = Money (currency (openingAmount (opening terms)))
        parts = accrue terms (accrualDate terms next) now
        (charged, figure) = roundInterest terms parts


amend
    :: BusinessCalendar
    -> FinancingTerms
    -> Int
    -> Amendment
    -> Due
    -> Progress
    -> Either ScheduleError ([PlannedLine], Progress)
amend calendar terms number (Amendment day change') due now = case change' of
    ChangeRate rate -> do
        onlyOnDueDate
        Right ([], now {knownRates = takeWhile ((< day) . fst) (knownRates now) <> [(day, rate)]})
    ChangeRepayment method
        | LevelPayment _ <- method, advance -> Left LevelPaymentInAdvance
        | otherwise -> Right ([], now {method' = method})
    ChangeDueDates rule
        | advance -> Left (AdvanceInterestAlreadyPaid day)
        | first : _ <- replaced, movedDate first < day -> Left (NewDueBeforeAmendment (movedDate first))
        | otherwise ->
            Right
                ( []
                , now {
                    months = rule
                    , upcoming = replaced
                    , nextNumber = nextNumber now + numberOfDues rule
                    }
                )
    Prepay amount effect whenPaid -> do
        onlyOnDueDate
        let
            paid = minor (toMoney amount)
            left = balance now - paid
        if left < 0 then Left (PrepaymentExceedsPrincipal day (money (balance now))) else Right ()
        method <- case (effect, method' now) of
            (KeepPayment, method) -> Right method
            (ReducePayment each, LevelPayment _) -> Right (LevelPayment each)
            (ReducePayment each, LevelPrincipal _) -> Right (LevelPrincipal each)
            (ReducePayment _, Bullet) -> Left (NoPaymentToReduce day)
        let
            parts = if advance then [] else carried now <> accrue terms until' now
            -- すべて返すなら次の期日がないので、利息も同時に払う
            payNow = whenPaid == PayWithPrepayment || left == 0
            settled = if payNow then parts else []
            (charged, figure) = roundInterest terms settled
            line =
                PlannedLine
                    (Prepayment number)
                    day
                    False
                    amountPaid
                    (money charged)
                    (money left)
                    (LineCalculation settled figure)
            amountPaid = toMoney amount
            after = now {balance = left, method' = method}
        Right
            ( [line]
            , if advance
                then after
                else
                    after {
                        accruedTo = until'
                        , startOfAccrual = if payNow then PeriodStart else WithinPeriod
                        , carried = if payNow then [] else parts
                        }
            )
    where
        replaced = case change' of
            ChangeDueDates rule -> duesFrom calendar (nextNumber now) rule
            _ -> []
        advance = timing (interest terms) == InAdvance
        money = Money (currency (openingAmount (opening terms)))
        onlyOnDueDate
            | advance && day /= movedDate due = Left (AdvanceInterestAlreadyPaid day)
            | otherwise = Right ()
        -- 期日が休日で動いた前後の数日は、利息を数える期間の外に出ることがある
        until' = max (accruedTo now) (min day (accrualDate terms due))


roundInterest :: FinancingTerms -> [InterestSegment] -> (Integer, RoundingResult)
roundInterest terms parts =
    calculateRounding
        (rounding (interest terms))
        (sum [toRational (minor (segmentPrincipal s)) * segmentRate s * yearFraction s | s <- parts])


-- | 利息をどの日まで数えるか。月割は日数を数えないので、期日が動いても変わらない。
accrualDate :: FinancingTerms -> Due -> Day
accrualDate terms due = case dayCount (interest terms) of
    Daily _ _ CountToMovedDate -> movedDate due
    Daily _ _ CountToOriginalDate -> originalDate due
    Monthly _ -> originalDate due


-- | 前に数え終えた日から指定の日までの利息を、利率が同じ区間に分ける。
accrue :: FinancingTerms -> Day -> Progress -> [InterestSegment]
accrue terms end now = case dayCount (interest terms) of
    Daily basis ends _ ->
        [ segment basis rate 0 (daysIn a b)
        | (a, b, rate) <- spans (addDays 1) (firstCounted ends) (lastCounted ends)
        ]
    Monthly basis ->
        [ segment basis rate whole broken
        | (a, b, rate) <- spans id start end
        , a < b
        , let
            (whole, broken) = wholeMonths (months now) a b
        ]
    where
        start = accruedTo now
        firstCounted ends
            | ends == ExcludeLastDay = start
            | ends == IncludeBothOnce && startOfAccrual now == OpeningDay = start
            | ends == IncludeBothEachPeriod && startOfAccrual now /= WithinPeriod = start
            | otherwise = addDays 1 start
        lastCounted ends = if ends == ExcludeLastDay then addDays (-1) end else end
        segment basis rate whole (ordinary, leap) =
            InterestSegment
                (Money (currency (openingAmount (opening terms))) (balance now))
                rate
                basis
                whole
                ordinary
                leap
        -- 区間を利率の適用開始日で切る。日数なら次の区間は翌日から、月割なら同じ日から始まる
        spans following a b =
            [ (from, to, rate)
            | ((since, rate), next) <-
                zip (knownRates now) (map (Just . fst) (drop 1 (knownRates now)) <> [Nothing])
            , let
                from = max a since
                to = maybe b (min b . lastBefore) next
            , from <= to
            ]
            where
                lastBefore day = if following day == day then day else addDays (-1) day


-- | 両端を含む日数を、平年とうるう年に分ける。
daysIn :: Day -> Day -> (Integer, Integer)
daysIn a b = (sum [n | (False, n) <- years], sum [n | (True, n) <- years])
    where
        yearOf day = let (y, _, _) = toGregorian day in y
        years =
            [ (isLeapYear y, 1 + diffDays (min b (fromGregorian y 12 31)) (max a (fromGregorian y 1 1)))
            | y <- [yearOf a .. yearOf b]
            ]


-- | 期日と同じ日で区切った月の数と、残りの日数。
wholeMonths :: DueDateRule -> Day -> Day -> (Int, (Integer, Integer))
wholeMonths rule a b = case (filter (>= a) near, filter (<= b) (reverse far)) of
    (first : _, final : _) | first <= final -> (monthsApart first final, daysBetween a first `both` daysBetween final b)
    _ -> (0, daysBetween a b)
    where
        near = [monthly rule (monthsApart (firstDueOn rule) a + k) | k <- [-1, 0, 1]]
        far = [monthly rule (monthsApart (firstDueOn rule) b + k) | k <- [-1, 0, 1]]
        daysBetween from to = if from < to then daysIn from (addDays (-1) to) else (0, 0)
        both (x, y) (z, w) = (x + z, y + w)
        monthsApart from to =
            let
                (y1, m1, _) = toGregorian from
                (y2, m2, _) = toGregorian to
            in
                fromInteger (y2 - y1) * 12 + m2 - m1


-- | 最初の期日から数えた月の期日。
monthly :: DueDateRule -> Int -> Day
monthly rule n = case dueDay rule of
    SameDayOfMonth -> shifted
    EndOfMonth -> monthEnd shifted
    where
        shifted = addGregorianMonthsClip (toInteger n) (firstDueOn rule)


monthEnd :: Day -> Day
monthEnd day = let (y, m, _) = toGregorian day in fromGregorian y m (gregorianMonthLength y m)


duesFrom :: BusinessCalendar -> Int -> DueDateRule -> [Due]
duesFrom calendar number rule =
    [ Due (number + n) original moved unsure
    | n <- [0 .. numberOfDues rule - 1]
    , let
        original = monthly rule (n * cycleInMonths rule)
        (moved, unsure) = moveDueDate calendar (holidayRule rule) original
    ]


-- | 休日の扱いに従って期日を動かす。休日か分からない日は動かさず、確かでないと示す。
moveDueDate :: BusinessCalendar -> HolidayRule -> Day -> (Day, Bool)
moveDueDate calendar rule original = case rule of
    KeepDueDate -> (original, False)
    PreviousBusinessDay -> toward (-1) original
    NextBusinessDay -> toward 1 original
    NextBusinessDayInMonth
        | fst next <= monthEnd original -> next
        | otherwise -> toward (-1) original
    where
        next = toward 1 original
        toward step day = case calendar day of
            Just True -> (day, False)
            Just False -> toward step (addDays step day)
            Nothing -> (day, True)


validateTerms :: BusinessCalendar -> FinancingTerms -> Validation [ScheduleError] ()
validateTerms calendar terms =
    validateRates
        *> validateDueDates (dueDates terms)
        *> check (all (> start) firstDates) FirstDueNotAfterOpening
        *> check (not (levelPayment && timing (interest terms) == InAdvance)) LevelPaymentInAdvance
    where
        start = openingOn (opening terms)
        firstDates =
            [ firstDueOn (dueDates terms)
            , fst (moveDueDate calendar (holidayRule (dueDates terms)) (firstDueOn (dueDates terms)))
            ]
        history = toList (rates terms)
        validateRates =
            traverse_ (\(day, rate) -> check (rate >= 0) (NegativeRate day)) history
                *> check (and (zipWith (<) (map fst history) (map fst (drop 1 history)))) RatesNotInOrder
                *> check (any ((<= start) . fst) history) NoRateAtOpening
        levelPayment = case repayment terms of
            LevelPayment _ -> True
            _ -> False


validateDueDates :: DueDateRule -> Validation [ScheduleError] ()
validateDueDates rule =
    check (cycleInMonths rule >= 1) (InvalidCycle (cycleInMonths rule))
        *> check
            (numberOfDues rule >= 1 && numberOfDues rule <= mostDues)
            (InvalidNumberOfDues (numberOfDues rule))
        *> check
            (dueDay rule == SameDayOfMonth || monthEnd (firstDueOn rule) == firstDueOn rule)
            (FirstDueNotAtMonthEnd (firstDueOn rule))
    where
        -- 毎月払いで 100 年。打ち間違いで終わらない計算を始めないための上限
        mostDues = 1200


validateAmendments :: FinancingTerms -> [Amendment] -> Validation [ScheduleError] ()
validateAmendments terms amendments =
    traverse_ validateOne amendments
        *> traverse_
            ( \(earlier, later) -> check (effectiveOn earlier <= effectiveOn later) (AmendmentOutOfOrder (effectiveOn later))
            )
            (zip amendments (drop 1 amendments))
    where
        validateOne (Amendment day change') =
            check (openingOn (opening terms) <= day) (AmendmentBeforeOpening day) *> case change' of
                ChangeRate rate -> check (rate >= 0) (NegativeRate day)
                ChangeDueDates rule ->
                    validateDueDates rule *> check (day <= firstDueOn rule) (NewDueBeforeAmendment (firstDueOn rule))
                _ -> ok ()
