-- | 貸付・借入の条件と、その変更・繰上返済（設計書 6.34.2・6.34.3）。
module Domain.Contract.Schedule.Terms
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
    , Amendment (..)
    , effectiveOn
    , TermsChange (..)
    , Prepayment (..)
    , PrepaymentEffect (..)
    , PrepaymentInterest (..)
    , BusinessCalendar
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Shared.Money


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
