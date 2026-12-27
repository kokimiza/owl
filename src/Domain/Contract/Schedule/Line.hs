-- | 予定表の行と、計算の根拠。
module Domain.Contract.Schedule.Line
    ( LineKey (..)
    , ScheduleItem (..)
    , isInstallment
    , PlannedLine (..)
    , paymentOf
    , differsFromComputed
    , ComputedFigure (..)
    , LineCalculation (..)
    , InterestSegment (..)
    , yearFraction
    , ScheduleError (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Contract.Schedule.Terms
import Domain.Shared.Money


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


-- | 毎回の返済の回か（実行日の利息・繰上返済ではない）。
isInstallment :: LineKey -> Bool
isInstallment = \case
    Installment _ -> True
    _ -> False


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


-- | 一回の支払額（元本と利息の合計）。
paymentOf :: PlannedLine -> Money
paymentOf l = (principal l) {minor = minor (principal l) + minor (interestAmount l)}


-- | 相手方の予定表の金額か期日が、計算と違うときの、計算した額。
differsFromComputed :: PlannedLine -> Maybe ComputedFigure
differsFromComputed l = case computedFigure l of
    Just computed
        | (dueOn l, principal l, interestAmount l, remaining l)
            /= ( computedDueOn computed
               , computedPrincipal computed
               , computedInterest computed
               , computedRemaining computed
               ) ->
            Just computed
    _ -> Nothing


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
    | -- | すぐ前と同じ変更（理由も同じ）
      AmendmentRepeated Day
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
