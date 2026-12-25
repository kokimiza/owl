{- | 前払・前受の期間配分（設計書 6.34.1・6.34.4, FR-SCH-008, PS7）。

総額・対象の期間・配分の方法から、期間ごとの配分額と未経過の残額を導く。結果は保存しない。
指定した日までの配分済みの額を総額から一度だけ丸めて求め、期間ごとの額はその差とする。
どの日の残額も、前の期間の丸めに左右されない。

入出金ではないので、期限の一覧や資金繰り予測の支払いとしては数えない。
-}
module Domain.Contract.Apportionment
    ( ApportionmentSide (..)
    , FirstMonth (..)
    , ApportionmentBasis (..)
    , ApportionmentTerms (..)
    , ApportionmentStatus (..)
    , Apportionment (..)
    , ApportionmentError (..)
    , validateApportionment
    , endApportionment
    , retractApportionment
    , isEndedBy
    , allocatedBy
    , unexpiredAmount
    , apportionmentBalance
    , residualAtEnd
    , AllocationShare (..)
    , ApportionedLine (..)
    , apportionedLines
    )
where

import Data.Data (Data)
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , diffDays
    , fromGregorian
    , gregorianMonthLength
    , toGregorian
    )
import GHC.Generics (Generic)

import Domain.Shared.DateRange (DateRange, containsDay, rangeEnd, rangeStart)
import Domain.Shared.Money
import Domain.Shared.Reason (Reason)


-- | 払ったのか、受け取ったのか。
data ApportionmentSide = PaidInAdvance | ReceivedInAdvance
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 月の途中から始まる期間を月割にするとき、始まる月に一か月分を配るか。
data FirstMonth = CountFirstMonth | SkipFirstMonth
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 配分の方法。月割は、月の末日に一か月分を配る。

どれが正しいかは契約と方針で決まるので、日付から推測せず、利用者が選ぶ。
-}
data ApportionmentBasis
    = ByDay
    | -- | 月の初日に始まり、月の末日に終わる期間
      ByCalendarMonth
    | -- | 月の途中から始まり、ちょうど何か月かの期間
      ByContractMonth FirstMonth
    deriving stock (Data, Eq, Generic, Show)


data ApportionmentTerms = ApportionmentTerms {
    apportionmentSide :: ApportionmentSide
    , apportionedTotal :: Positive
    , servicePeriod :: DateRange
    , apportionmentBasis :: ApportionmentBasis
    , apportionmentRounding :: RoundingMethod
    }
    deriving stock (Data, Eq, Generic, Show)


data ApportionmentStatus
    = Apportioning
    | -- | 途中で終えた。日付は、サービスを受けなくなった最初の日。金額は返された（返した）額で、残額とは別の事実
      EndedEarly Day Money Reason
    | -- | 誤って記録したので取り消した
      ApportionmentRetracted Reason
    deriving stock (Data, Eq, Generic, Show)


{- | 契約の中の、一つの配分。毎年の保険料のように、一つの契約がいくつも持てる。
番号は契約ごとに 1 からで、取り消した番号も使い回さない。
-}
data Apportionment = Apportionment {
    apportionmentNumber :: Int
    , apportionmentTerms :: ApportionmentTerms
    , apportionmentStatus :: ApportionmentStatus
    }
    deriving stock (Data, Eq, Generic, Show)


data ApportionmentError
    = -- | 期間が、月の初日から月の末日までではない
      NotWholeCalendarMonths
    | -- | 期間が、ちょうど何か月かになっていない
      NotWholeContractMonths
    | -- | 月の初日に始まるので、始まる月の扱いを選ぶ必要がない
      StartsOnFirstOfMonth
    | NoSuchApportionment Int
    | -- | 終えたか取り消した配分
      ApportionmentNotRunning Int
    | -- | 終えた日が、対象の期間の外にある
      EndOutsidePeriod Day
    | -- | 返された額が、負か総額を超える
      InvalidRefund Money
    deriving stock (Data, Eq, Generic, Show)


validateApportionment :: ApportionmentTerms -> [ApportionmentError]
validateApportionment terms = case apportionmentBasis terms of
    ByDay -> []
    ByCalendarMonth -> [NotWholeCalendarMonths | not (startsMonth && isMonthEnd (rangeEnd period))]
    ByContractMonth _ ->
        [StartsOnFirstOfMonth | startsMonth]
            <> [NotWholeContractMonths | addDays 1 (rangeEnd period) /= monthsAfterStart (contractMonths period)]
    where
        period = servicePeriod terms
        startsMonth = isMonthStart (rangeStart period)
        monthsAfterStart n = addGregorianMonthsClip n (rangeStart period)


-- | 途中で終える。残額と返金額が違っても、どちらも書き換えない。
endApportionment
    :: Day -> Money -> Reason -> Apportionment -> Either [ApportionmentError] Apportionment
endApportionment on refund reason a
    | apportionmentStatus a /= Apportioning = Left [ApportionmentNotRunning (apportionmentNumber a)]
    | null problems = Right a {apportionmentStatus = EndedEarly on refund reason}
    | otherwise = Left problems
    where
        terms = apportionmentTerms a
        problems =
            [EndOutsidePeriod on | not (containsDay (servicePeriod terms) on)]
                <> [InvalidRefund refund | refund < functionalMoney 0 || refund > toMoney (apportionedTotal terms)]


retractApportionment :: Reason -> Apportionment -> Either [ApportionmentError] Apportionment
retractApportionment reason a = case apportionmentStatus a of
    ApportionmentRetracted _ -> Left [ApportionmentNotRunning (apportionmentNumber a)]
    _ -> Right a {apportionmentStatus = ApportionmentRetracted reason}


-- | その日には、途中で終えていたか。
isEndedBy :: Day -> Apportionment -> Bool
isEndedBy on a = case apportionmentStatus a of
    EndedEarly ended _ _ -> ended <= on
    _ -> False


-- | 配分の割合の分子と分母（日数か月数）。
data AllocationShare = AllocationShare {elapsedUnits :: Integer, totalUnits :: Integer}
    deriving stock (Eq, Show)


-- | 指定した日の終わりまでに配った額と、その根拠。途中で終えたことは見ない。
allocatedBy :: ApportionmentTerms -> Day -> (AllocationShare, RoundingResult)
allocatedBy terms on = (share, snd (calculateRounding (apportionmentRounding terms) figure))
    where
        share = shareOn terms on
        figure =
            fromInteger (minor (toMoney (apportionedTotal terms)) * elapsedUnits share)
                / fromInteger (totalUnits share)


-- | 指定した日の終わりの、未経過の残額。
unexpiredAmount :: ApportionmentTerms -> Day -> Money
unexpiredAmount terms on =
    functionalMoney (minor (toMoney (apportionedTotal terms)) - rounded (snd (allocatedBy terms on)))


-- | 配分に残っている額。途中で終えた後と、取り消した配分には残らない。
apportionmentBalance :: Day -> Apportionment -> Money
apportionmentBalance on a = case apportionmentStatus a of
    ApportionmentRetracted _ -> functionalMoney 0
    _ | isEndedBy on a -> functionalMoney 0
    _ -> unexpiredAmount (apportionmentTerms a) on


-- | 途中で終えたときの未経過の残額と、返された額。
residualAtEnd :: Apportionment -> Maybe (Money, Money)
residualAtEnd a = case apportionmentStatus a of
    EndedEarly on refund _ -> Just (unexpiredAmount (apportionmentTerms a) (addDays (-1) on), refund)
    _ -> Nothing


-- | 一つの月に配る額。日付は月の末日で、日割の最後は対象の期間の末日。
data ApportionedLine = ApportionedLine {
    lineThrough :: Day
    , lineAllocated :: Money
    , lineUnexpired :: Money
    -- ^ この日の終わりの残額
    , lineShare :: AllocationShare
    , lineFigure :: RoundingResult
    -- ^ この日までに配った額の、丸める前の値と端数処理
    }
    deriving stock (Eq, Show)


-- | 月ごとの配分。途中で終えたら、その前の日までの分だけになる。
apportionedLines :: Apportionment -> [ApportionedLine]
apportionedLines a = case apportionmentStatus a of
    ApportionmentRetracted _ -> []
    Apportioning -> linesUntil (lastAllocationOn terms)
    EndedEarly on _ _ -> linesUntil (min (addDays (-1) on) (lastAllocationOn terms))
    where
        terms = apportionmentTerms a
        linesUntil final = zipWith line (0 : map (rounded . snd . allocatedBy terms) days) days
            where
                days = [day | day <- dividingDays final, elapsedUnits (shareOn terms day) > 0]
        line before day =
            let
                (share, figure) = allocatedBy terms day
            in
                ApportionedLine {
                    lineThrough = day
                    , lineAllocated = functionalMoney (rounded figure - before)
                    , lineUnexpired = unexpiredAmount terms day
                    , lineShare = share
                    , lineFigure = figure
                    }
        monthEnds = iterate (monthEnd . addDays 1) (monthEnd (rangeStart (servicePeriod terms)))
        dividingDays final = case apportionmentBasis terms of
            ByDay
                | final < rangeStart (servicePeriod terms) -> []
                | otherwise -> takeWhile (< final) monthEnds <> [final]
            _ -> takeWhile (<= final) monthEnds


-- | 最後に配る日。
lastAllocationOn :: ApportionmentTerms -> Day
lastAllocationOn terms = case apportionmentBasis terms of
    ByDay -> rangeEnd (servicePeriod terms)
    _ ->
        addDays (-1) (addGregorianMonthsClip (totalUnits (shareOn terms start)) (firstAllocatedMonth terms))
    where
        start = rangeStart (servicePeriod terms)


-- | 月割で、最初に一か月分を配る月の初日。
firstAllocatedMonth :: ApportionmentTerms -> Day
firstAllocatedMonth terms = case apportionmentBasis terms of
    ByContractMonth SkipFirstMonth -> addDays 1 (monthEnd start)
    _ -> monthStart start
    where
        start = rangeStart (servicePeriod terms)


shareOn :: ApportionmentTerms -> Day -> AllocationShare
shareOn terms on = case apportionmentBasis terms of
    ByDay ->
        let
            whole = diffDays (rangeEnd period) (rangeStart period) + 1
        in
            clamped whole (diffDays on (rangeStart period) + 1)
    _ ->
        clamped (contractMonths period) (monthIndex (addDays 1 on) - monthIndex (firstAllocatedMonth terms))
    where
        period = servicePeriod terms
        clamped whole elapsed = AllocationShare (max 0 (min whole elapsed)) whole


-- | 期間の月数。ちょうどの月数でなければ、超えない月数（1 より小さくしない。割合の分母になる）。
contractMonths :: DateRange -> Integer
contractMonths period = max 1 $ if addGregorianMonthsClip crossed start > next then crossed - 1 else crossed
    where
        start = rangeStart period
        next = addDays 1 (rangeEnd period)
        crossed = monthIndex next - monthIndex start


monthIndex :: Day -> Integer
monthIndex day = let (y, m, _) = toGregorian day in y * 12 + toInteger m


monthStart :: Day -> Day
monthStart day = let (y, m, _) = toGregorian day in fromGregorian y m 1


monthEnd :: Day -> Day
monthEnd day = let (y, m, _) = toGregorian day in fromGregorian y m (gregorianMonthLength y m)


isMonthStart, isMonthEnd :: Day -> Bool
isMonthStart day = day == monthStart day
isMonthEnd day = day == monthEnd day
