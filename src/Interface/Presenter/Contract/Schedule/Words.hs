-- | 条件・期日・計算の根拠を表す語
module Interface.Presenter.Contract.Schedule.Words
    ( paymentStatusText
    , purposeText
    , amendmentText
    , scheduleNotes
    , lineName
    , lineText
    , notes
    , dueText
    , marked
    , sideText
    , methodText
    , dueRuleText
    , countText
    , timingText
    , roundingText
    , basisText
    )
where

import Data.List (intersperse)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits, moneyText)
import Interface.Catalog.Language (Language)
import Query.ScheduleView


paymentStatusText :: Language -> PaymentStatus -> Text
paymentStatusText lang = \case
    Planned -> sayStatusPlanned lang
    NotMatched -> sayStatusNotMatched lang
    AwaitsPosting -> sayStatusAwaits lang
    PartlyPaid -> sayStatusPartly lang
    Paid -> sayStatusPaid lang
    NeedsReview -> sayStatusReview lang


purposeText :: Language -> SettlementPurpose -> Text
purposeText lang = \case
    Fees -> sayPurposeFees lang
    Interest -> sayPurposeInterest lang
    Principal -> sayPurposePrincipal lang


-- | 何をどう変えたか。
amendmentText :: Language -> Amendment -> Text
amendmentText lang = \case
    TermsAmended _ (ChangeRate rate) -> sayChangeRate lang (percentText rate)
    TermsAmended _ (ChangeRepayment method') -> sayChangeRepayment lang (methodText lang method')
    TermsAmended _ (ChangeDueDates rule) -> sayChangeDues lang (dueRuleText lang rule)
    TermsAmended _ (ChangeInterest count method') -> sayChangeInterest lang (countText lang count) (roundingText lang method')
    PrincipalPrepaid _ (Prepayment amount effect whenPaid) ->
        sayPrepaid
            lang
            (moneyText lang (toMoney amount))
            ( case effect of
                KeepPayment -> sayKeepPayment lang
                ReducePayment each -> sayReducePayment lang (moneyText lang (toMoney each))
            )
            ( case whenPaid of
                PayWithPrepayment -> sayPayNow lang
                PayOnNextDue -> sayPayNext lang
            )


-- | 予定の読み方の注意。画面と、書き出したときの知らせの両方に添える。
scheduleNotes :: Language -> ScheduleView -> [Text]
scheduleNotes lang = notes lang . either (const []) id . viewLines


-- | 文の中で回を指す言い方。
lineName :: Language -> LineKey -> Text
lineName lang = \case
    Installment n -> sayLineNumber lang n
    key -> lineText lang key


lineText :: Language -> LineKey -> Text
lineText lang = \case
    Installment n -> sayInstallment lang n
    OpeningInterest -> sayOpeningInterest lang
    PrepaymentLine _ -> sayPrepaymentLine lang


notes :: Language -> [PlannedLine] -> [Text]
notes lang shown = [sayNoteUncertain lang | any dueUncertain shown] <> [sayNoteUnmatched lang]


dueText :: Language -> PlannedLine -> Text
dueText lang l = marked lang l (T.show (dueOn l))


-- | 期日が動くかもしれない回の日付に印を付ける。
marked :: Language -> PlannedLine -> Text -> Text
marked lang l = if dueUncertain l then sayUncertainMark lang else id


sideText :: Language -> FinancingSide -> Text
sideText lang = \case
    Lent -> sayLent lang
    Borrowed -> sayBorrowed lang


methodText :: Language -> RepaymentMethod -> Text
methodText lang = \case
    LevelPayment amount -> sayLevelPayment lang (moneyText lang (toMoney amount))
    LevelPrincipal amount -> sayLevelPrincipal lang (moneyText lang (toMoney amount))
    Bullet -> sayBullet lang


dueRuleText :: Language -> DueDateRule -> Text
dueRuleText lang rule =
    sayDueRule
        lang
        ( case dueDay rule of
            SameDayOfMonth -> saySameDay lang
            EndOfMonth -> sayMonthEnd lang
        )
        (T.show (firstDueOn rule))
        ( case holidayRule rule of
            KeepDueDate -> sayHolidayKeep lang
            PreviousBusinessDay -> sayHolidayPrevious lang
            NextBusinessDay -> sayHolidayNext lang
            NextBusinessDayInMonth -> sayHolidayInMonth lang
        )
        (cycleInMonths rule)
        (numberOfDues rule)


countText :: Language -> DayCount -> Text
countText lang = \case
    Daily basis ends moved ->
        sayDaily
            lang
            (yearText basis)
            ( case ends of
                ExcludeLastDay -> sayEndsFirst lang
                ExcludeFirstDay -> sayEndsLast lang
                IncludeBothDays -> sayEndsBoth lang
                ExcludeBothDays -> sayEndsNeither lang
            )
            ( case moved of
                CountToMovedDate -> sayCountToMoved lang
                CountToOriginalDate -> sayCountToOriginal lang
            )
    Monthly basis -> sayMonthly lang (yearText basis)
    where
        yearText = \case
            Over365 -> sayOver365 lang
            OverActualYear -> sayOverActual lang


timingText :: Language -> InterestTiming -> Text
timingText lang = \case
    InArrears -> sayArrears lang
    InAdvance -> sayAdvance lang


roundingText :: Language -> RoundingMethod -> Text
roundingText lang = \case
    Down -> sayRoundDown lang
    Up -> sayRoundUp lang
    HalfUp -> sayRoundHalfUp lang
    HalfEven -> sayRoundHalfEven lang


-- | 元本 × 利率 × 期間の区間ごとの式と、丸める前の値・端数処理。
basisText :: Language -> LineCalculation -> Text
basisText lang (LineCalculation parts figure)
    | null counted = sayNoInterest lang
    | otherwise =
        sayBasis
            lang
            (decimalText exactPlaces (exact figure))
            (T.intercalate plusSign (map part counted))
            (roundingText lang (method figure))
    where
        counted = filter ((> 0) . yearFraction) parts
        exactPlaces = 4
        part s =
            saySegment
                lang
                (groupDigits (minor (segmentPrincipal s)))
                (lengthText s)
                (percentText (segmentRate s))
        lengthText s = case lengths s of
            [one] -> one
            several -> sayBracketed lang (T.concat (intersperse plusSign several))
        lengths s =
            [sayMonths lang (segmentMonths s) | segmentMonths s > 0]
                <> case segmentBasis s of
                    Over365 ->
                        [ sayDays lang (T.show (segmentDays s + segmentLeapDays s)) 365
                        | segmentDays s + segmentLeapDays s > 0
                        ]
                    OverActualYear ->
                        [sayDays lang (T.show (segmentDays s)) 365 | segmentDays s > 0]
                            <> [sayDays lang (T.show (segmentLeapDays s)) 366 | segmentLeapDays s > 0]
