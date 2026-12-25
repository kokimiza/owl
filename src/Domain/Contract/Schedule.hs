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
    , effectiveOn
    , TermsChange (..)
    , Prepayment (..)
    , PrepaymentEffect (..)
    , BusinessCalendar
    , LineKey (..)
    , PlannedLine (..)
    , ComputedFigure (..)
    , LineCalculation (..)
    , InterestSegment (..)
    , yearFraction
    , ScheduleError (..)
    , deriveSchedule
    , ScheduleItem (..)
    , InterestPosition (..)
    , PositionKind (..)
    , interestPosition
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


-- | 利息の期間ごとの、両端の日の数え方。
data BoundaryDays
    = -- | 初日算入・最終日不算入
      ExcludeLastDay
    | -- | 初日不算入・最終日算入
      ExcludeFirstDay
    | -- | 両端入。途中の期日は、前の期間と次の期間の両方で数える
      IncludeBothDays
    | -- | 両端落
      ExcludeBothDays
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 期日が休日で動いたとき、利息をどの日まで数えるか。
data MovedDates = CountToMovedDate | CountToOriginalDate
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data InterestTiming = InArrears | InAdvance
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 予定を変える記録。記録した順で、日付は後戻りしない。
data Amendment
    = -- | 適用開始日と、変える条件
      TermsAmended Day TermsChange
    | PrincipalPrepaid Day Prepayment
    deriving stock (Data, Eq, Generic, Show)


effectiveOn :: Amendment -> Day
effectiveOn = \case
    TermsAmended day _ -> day
    PrincipalPrepaid day _ -> day


data TermsChange
    = ChangeRate Rational
    | ChangeRepayment RepaymentMethod
    | -- | 適用開始日以後の回を、新しい期日の列に置き換える
      ChangeDueDates DueDateRule
    | {- | 利息の数え方と端数処理。適用開始日以後に始まる利息の期間から使い、
      途中の期間は元の約束のまま数え終える
      -}
      ChangeInterest DayCount RoundingMethod
    deriving stock (Data, Eq, Generic, Show)


data Prepayment = Prepayment {
    prepaidAmount :: Positive
    , prepaymentEffect :: PrepaymentEffect
    , prepaymentInterest :: PrepaymentInterest
    }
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
    | -- | 何件目の変更の記録による繰上返済か
      PrepaymentLine Int
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 予定から作る仕訳の候補が、何のためのものか。
data ScheduleItem
    = PlannedPayment LineKey
    | -- | 指定した日までの利息の見越し・繰延べ
      InterestThrough Day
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
    , computedFigure :: Maybe ComputedFigure
    -- ^ 相手方の予定表の金額に置き換えた回の、計算した額（PS9）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 相手方の予定表（番号で指す）に置き換えられた、計算した額。
data ComputedFigure = ComputedFigure {
    replacedBy :: Int
    , computedDueOn :: Day
    , computedPrincipal :: Money
    , computedInterest :: Money
    , computedRemaining :: Money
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
    (opened, start) <- openingProgress calendar terms amendments
    either (Left . pure) (Right . (opened <>)) (planFrom calendar terms start)


-- | 条件を確かめ、元本の始まりの日の状態を作る。先払いなら、その日に払う利息の回も返す。
openingProgress
    :: BusinessCalendar
    -> FinancingTerms
    -> [Amendment]
    -> Either [ScheduleError] ([PlannedLine], Timeline)
openingProgress calendar terms amendments = do
    toEither (validateTerms calendar terms *> validateAmendments terms amendments)
    let
        dues = duesFrom calendar 1 (dueDates terms)
        start =
            Progress {
                balance = minor (openingAmount (opening terms))
                , accruedTo = openingOn (opening terms)
                , startOfAccrual = PeriodStart
                , carried = []
                , knownRates = toList (rates terms)
                , method' = repayment terms
                , convention = interest terms
                , nextConvention = interest terms
                , months = dueDates terms
                , upcoming = dues
                , nextNumber = 1 + numberOfDues (dueDates terms)
                }
        numbered = zip [1 ..] amendments
    Right case (timing (interest terms), dues) of
        (InAdvance, firstDue : _) ->
            let
                (line, after) = interestAhead terms OpeningInterest (openingOn (opening terms), False) 0 firstDue start
            in
                ([line], (after, numbered))
        _ -> ([], (start, numbered))


-- | 途中の値と、まだ反映していない変更。
type Timeline = (Progress, [(Int, Amendment)])


-- | 期日の列の一つ。
data Due = Due {
    dueNumber :: Int
    , originalDate :: Day
    , movedDate :: Day
    , uncertain :: Bool
    }


-- | 次に数える利息の期間が、どこから始まるか。両端を数える約束で、最初の日を数えるかが変わる。
data StartOfAccrual = PeriodStart | WithinPeriod
    deriving stock Eq


-- | 数え終える日で利息の期間が終わるか、次の期日まで続くか。
data PeriodEnd = EndsPeriod | Continues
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
    , convention :: InterestConvention
    , nextConvention :: InterestConvention
    -- ^ 次に始まる利息の期間から使う約束
    , months :: DueDateRule
    -- ^ 月割の区切りになる期日の規則
    , upcoming :: [Due]
    , nextNumber :: Int
    }


-- | 期日と条件の変更を、日付の順に一つずつ反映する。
planFrom :: BusinessCalendar -> FinancingTerms -> Timeline -> Either ScheduleError [PlannedLine]
planFrom calendar terms now = case nextStep calendar terms now of
    Nothing -> Right []
    Just (_, taken) -> do
        (made, after) <- taken
        (made <>) <$> planFrom calendar terms after


-- | 次に来る期日か変更の日と、それを反映した結果。もう何もなければ 'Nothing'。
nextStep
    :: BusinessCalendar
    -> FinancingTerms
    -> Timeline
    -> Maybe (Day, Either ScheduleError ([PlannedLine], Timeline))
nextStep calendar terms (now, pending) = case (upcoming now, pending) of
    (_, late) | balance now == 0 -> case late of
        [] -> Nothing
        (_, amendment) : _ -> Just (effectiveOn amendment, Left (NothingLeftToAmend (effectiveOn amendment)))
    ([], _) -> Nothing
    (due : _, (number, amendment) : rest)
        | effectiveOn amendment < movedDate due
            || (effectiveOn amendment == movedDate due && comesBeforeLine amendment) ->
            Just
                ( effectiveOn amendment
                , (\(made, after) -> (made, (after, rest))) <$> amend calendar terms number amendment due now
                )
    (due : later, _) ->
        Just
            (movedDate due, (\(line, after) -> ([line], (after, pending))) <$> installment terms due later now)
    where
        -- 条件の変更はその日の回から効く。繰上返済は、その日の回を払った後の元本に充てる。
        -- 先払いでは、その日の回で次の期間の利息を払うので、先に充てる
        comesBeforeLine = \case
            PrincipalPrepaid _ _ -> timing (interest terms) == InAdvance
            _ -> True


-- | ある日の終わりに、期日の来ていない利息がどうなっているか。
data InterestPosition = InterestPosition {
    positionKind :: PositionKind
    , positionAmount :: Money
    , positionCalculation :: LineCalculation
    -- ^ その日までに発生した分の計算（先払いなら、払った利息のうち経過した分）
    }
    deriving stock (Data, Eq, Generic, Show)


data PositionKind
    = -- | 発生したが、まだ期日が来ていない（見越し）
      Accrued
    | -- | 払ったが、まだ期間が過ぎていない（繰延べ）。払った額
      Unexpired Money
    deriving stock (Data, Eq, Generic, Show)


{- | 指定した日の終わりの利息の見越し・繰延べ（設計書 6.34.4）。

その日が期日なら、その回は払うべきものとして数え終えている。元本の始まる前と、返し終えた後は 'Nothing'。
丸めは予定の回と同じ方式で一度だけ行う。
-}
interestPosition
    :: BusinessCalendar
    -> FinancingTerms
    -> [Amendment]
    -> Day
    -> Either [ScheduleError] (Maybe InterestPosition)
interestPosition calendar terms amendments day
    | day < openingOn (opening terms) = Right Nothing
    | otherwise = do
        (_, start) <- openingProgress calendar terms amendments
        now <- either (Left . pure) Right (advanceTo start)
        Right case upcoming now of
            due : _ | balance now > 0 -> Just (positionAt now due)
            _ -> Nothing
    where
        advanceTo timeline = case nextStep calendar terms timeline of
            Just (on, taken) | on <= day -> taken >>= advanceTo . snd
            _ -> Right (fst timeline)
        money = Money (currency (openingAmount (opening terms)))
        positionAt now due =
            let
                end = accrualDate now due
                -- 最後の日を数えない約束でも、指定した日そのものは過ぎているので数える
                through = case dayCount (convention now) of
                    Daily _ ExcludeLastDay _ -> addDays 1 day
                    _ -> day
                elapsedTo = max (accruedTo now) (min through end)
                -- 期間の終わりまで来ていれば、期間としての数え方をそのまま使う
                ending = if day >= end then EndsPeriod else Continues
                elapsed = carried now <> accrue terms ending elapsedTo now
                (earned, figure) = roundInterest now elapsed
                (paid, _) = roundInterest now (accrue terms EndsPeriod end now)
            in
                case timing (interest terms) of
                    InArrears -> InterestPosition Accrued (money earned) (LineCalculation elapsed figure)
                    InAdvance ->
                        InterestPosition (Unexpired (money paid)) (money (paid - earned)) (LineCalculation elapsed figure)


installment
    :: FinancingTerms -> Due -> [Due] -> Progress -> Either ScheduleError (PlannedLine, Progress)
installment terms due later now = case timing (interest terms) of
    InArrears -> do
        let
            parts = carried now <> accrue terms EndsPeriod (accrualDate now due) now
            (charged, figure) = roundInterest now parts
        repaid <- principalPart charged
        let
            left = balance now - repaid
        Right
            ( line repaid charged left (LineCalculation parts figure) Nothing
            , now {
                balance = left
                , accruedTo = accrualDate now due
                , startOfAccrual = PeriodStart
                , convention = nextConvention now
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
                    , accruedTo = accrualDate now due
                    , startOfAccrual = PeriodStart
                    , upcoming = later
                    }
        Right case later of
            next : _ -> interestAhead terms key (movedDate due, uncertain due) repaid next after
            [] -> (line repaid 0 0 (LineCalculation [] (snd (roundInterest now []))) Nothing, after)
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
        Nothing
    , now
    )
    where
        money = Money (currency (openingAmount (opening terms)))
        parts = accrue terms EndsPeriod (accrualDate now next) now
        (charged, figure) = roundInterest now parts


amend
    :: BusinessCalendar
    -> FinancingTerms
    -> Int
    -> Amendment
    -> Due
    -> Progress
    -> Either ScheduleError ([PlannedLine], Progress)
amend calendar terms number amendment due now = case amendment of
    TermsAmended _ (ChangeRate rate) -> do
        onlyOnDueDate
        Right ([], now {knownRates = takeWhile ((< day) . fst) (knownRates now) <> [(day, rate)]})
    TermsAmended _ (ChangeRepayment method)
        | LevelPayment _ <- method, advance -> Left LevelPaymentInAdvance
        | otherwise -> Right ([], now {method' = method})
    TermsAmended _ (ChangeInterest count rounding') ->
        let
            agreed = (convention now) {dayCount = count, rounding = rounding'}
        in
            -- 先払いでは、この後の回から始まる期間の利息を払う
            Right ([], now {convention = if advance then agreed else convention now, nextConvention = agreed})
    TermsAmended _ (ChangeDueDates rule)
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
    PrincipalPrepaid _ (Prepayment amount effect whenPaid) -> do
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
            parts =
                if advance
                    then []
                    else carried now <> accrue terms (if payNow then EndsPeriod else Continues) until' now
            -- すべて返すなら次の期日がないので、利息も同時に払う
            payNow = whenPaid == PayWithPrepayment || left == 0
            settled = if payNow then parts else []
            (charged, figure) = roundInterest now settled
            line =
                PlannedLine
                    (PrepaymentLine number)
                    day
                    False
                    amountPaid
                    (money charged)
                    (money left)
                    (LineCalculation settled figure)
                    Nothing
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
                        , convention = if payNow then nextConvention now else convention now
                        , carried = if payNow then [] else parts
                        }
            )
    where
        day = effectiveOn amendment
        replaced = case amendment of
            TermsAmended _ (ChangeDueDates rule) -> duesFrom calendar (nextNumber now) rule
            _ -> []
        advance = timing (interest terms) == InAdvance
        money = Money (currency (openingAmount (opening terms)))
        onlyOnDueDate
            | advance && day /= movedDate due = Left (AdvanceInterestAlreadyPaid day)
            | otherwise = Right ()
        -- 期日が休日で動いた前後の数日は、利息を数える期間の外に出ることがある
        until' = max (accruedTo now) (min day (accrualDate now due))


roundInterest :: Progress -> [InterestSegment] -> (Integer, RoundingResult)
roundInterest now parts =
    calculateRounding
        (rounding (convention now))
        (sum [toRational (minor (segmentPrincipal s)) * segmentRate s * yearFraction s | s <- parts])


-- | 利息をどの日まで数えるか。月割は日数を数えないので、期日が動いても変わらない。
accrualDate :: Progress -> Due -> Day
accrualDate now due = case dayCount (convention now) of
    Daily _ _ CountToMovedDate -> movedDate due
    Daily _ _ CountToOriginalDate -> originalDate due
    Monthly _ -> originalDate due


-- | 前に数え終えた日から指定の日までの利息を、利率が同じ区間に分ける。
accrue :: FinancingTerms -> PeriodEnd -> Day -> Progress -> [InterestSegment]
accrue terms ending end now = case dayCount (convention now) of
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
        -- 期間を途中で分けた日は、初日を数える約束なら後ろの、数えない約束なら前の区間で一度だけ数える
        firstCounted ends = case ends of
            ExcludeLastDay -> start
            IncludeBothDays | startOfAccrual now == PeriodStart -> start
            _ -> addDays 1 start
        lastCounted ends = case ends of
            ExcludeLastDay -> addDays (-1) end
            ExcludeBothDays | ending == EndsPeriod -> addDays (-1) end
            _ -> end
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
        validateOne amendment =
            check (openingOn (opening terms) <= day) (AmendmentBeforeOpening day) *> case amendment of
                TermsAmended _ (ChangeRate rate) -> check (rate >= 0) (NegativeRate day)
                TermsAmended _ (ChangeDueDates rule) ->
                    validateDueDates rule *> check (day <= firstDueOn rule) (NewDueBeforeAmendment (firstDueOn rule))
                _ -> ok ()
            where
                day = effectiveOn amendment
