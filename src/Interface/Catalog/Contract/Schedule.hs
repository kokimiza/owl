{-# LANGUAGE TemplateHaskell #-}

{- | 文言：返済の予定（@owl schedule@、設計書 6.34.7）。
文言の正本は @messages/contract/schedule/@ の JSON 定義。
-}
module Interface.Catalog.Contract.Schedule
    ( sayListHeading
    , sayEmpty
    , sayNotFound
    , sayCandidates
    , sayCandidate
    , sayNoValue
    , sayColContract
    , sayColTitle
    , sayColCounterparty
    , sayColSide
    , sayColNext
    , sayColPrincipal
    , sayColInterest
    , sayColPayment
    , sayColBalance
    , sayColLine
    , sayColDue
    , sayColBasis
    , sayLent
    , sayBorrowed
    , sayTitle
    , sayCounterparty
    , sayInception
    , sayCarriedIn
    , sayRate
    , sayRepayment
    , sayLevelPayment
    , sayLevelPrincipal
    , sayBullet
    , sayDues
    , sayDueRule
    , saySameDay
    , sayMonthEnd
    , sayHolidayKeep
    , sayHolidayPrevious
    , sayHolidayNext
    , sayHolidayInMonth
    , sayConvention
    , sayDaily
    , sayMonthly
    , sayOver365
    , sayOverActual
    , sayEndsFirst
    , sayEndsLast
    , sayEndsBoth
    , sayEndsNeither
    , sayCountToMoved
    , sayCountToOriginal
    , sayArrears
    , sayAdvance
    , sayRoundDown
    , sayRoundUp
    , sayRoundHalfUp
    , sayRoundHalfEven
    , sayRecordedIn
    , sayEvidence
    , sayNoEvidence
    , sayChanges
    , sayChangeLine
    , sayChangeRate
    , sayChangeRepayment
    , sayChangeDues
    , sayChangeInterest
    , sayPrepaid
    , sayKeepPayment
    , sayReducePayment
    , sayPayNow
    , sayPayNext
    , sayInstallment
    , sayOpeningInterest
    , sayPrepaymentLine
    , saySegment
    , sayMonths
    , sayDays
    , sayBracketed
    , sayBasis
    , sayNoInterest
    , sayUncertainMark
    , sayFinished
    , sayNoteUnmatched
    , sayNoteUncertain
    , sayBroken
    , sayColMayMove
    , scheduleDocumentKind
    , sayNextReceived
    , sayNextPaid
    , sayBalanceNow
    , sayEndsOn
    , sayWarnFinal
    , sayWarnEarly
    , sayWarnOf
    , sayTotalOf
    , sayPastCount
    , sayLaterCount
    , sayMoreHint
    , sayReasonHint
    , sayReasonTitle
    , sayLineNumber
    , sayComputed
    , sayDiffMore
    , sayDiffLess
    , sayDiffSame
    , sayDiffPrincipal
    , sayDiffRate
    , sayDiffDays
    , sayPeriodDays
    , sayPeriodMonths
    , sayRateByTerms
    , sayRateByChange
    , sayNoPayment
    , sayTriedOnly
    , sayBrokenTerms
    , sayTimelineHeading
    , sayTimelineNote
    , sayProgressLabel
    , sayProgressValue
    , sayEarlierRow
    , sayYearRow
    , sayChangeRow
    , sayEarlierDetail
    , sayYearDetail
    , sayFoldHint
    , sayRecordTitle
    , sayNoRecord
    , sayNoTerms
    , sayMarkNext
    , sayMarkOpen
    , sayMarkClosed
    , dayText
    , percentText
    , decimalText
    , plusSign
    , sayColStatus
    , sayStatusPlanned
    , sayStatusNotMatched
    , sayStatusAwaits
    , sayStatusPartly
    , sayStatusPaid
    , sayStatusReview
    , sayPastSummary
    , sayStatusCount
    , sayStateLine
    , sayStillToPay
    , sayBeyondPlan
    , sayMatchCounts
    , sayMatchAwaits
    , sayMatchLapsed
    , sayMatchUnsupported
    , sayPartOf
    , sayPurposeFees
    , sayPurposeInterest
    , sayPurposePrincipal
    , sayBasisContract
    , sayBasisAgreed
    , sayBasisLaw
    , sayAccruedNow
    , sayUnexpiredNow
    , sayWarnLeftBehind
    , sayWarnDiffer
    , sayWarnNewSchedule
    , sayNoStatement
    , sayStatementLine
    , sayStatementWithdrawn
    , sayNoDifference
    , sayCompareNote
    , sayStatedReason
    , sayComputedReason
    , sayColComputed
    , sayColDifference
    , sayColBalanceDifference
    , sayColStatedBy
    , sayColPrincipalDifference
    , sayColInterestDifference
    , signedText
    , sayNoEntryMatched
    , sayColPaidInterest
    , sayColPaidPrincipal
    , sayColEntries
    , sayMarkPaid
    , sayMarkPartly
    , sayMarkAwaits
    , sayMarkNotMatched
    , sayMarkReview
    , sayColPlainPrincipal
    , sayColPlainInterest
    , sayColPlainBalance
    , sayWithinPeriod
    , sayNotRecorded
    , sayYearPrepaidMark
    , sayYearChangedMark
    , sayYearPrepaid
    , sayYearChanged
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, DayOfWeek (..))
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Data.Time.Calendar qualified as Calendar

import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 書き出す文書の種類。言語によらない。
scheduleDocumentKind :: Text
scheduleDocumentKind = "loan-schedule"


plusSign :: Text
plusSign = " + "


-- | 利率。3/100 を @3%@ と示す。
percentText :: Rational -> Text
percentText yearly = decimalText 6 (yearly * 100) <> "%"


-- | 指定の桁までの小数（0 以上の値）。続きがあれば @…@ を付け、丸めたように見せない。
decimalText :: Int -> Rational -> Text
decimalText places value = groupDigits whole <> fraction <> (if rest == 0 then "" else "…")
    where
        scale = 10 ^ places
        (scaled, rest) = properFraction (value * fromInteger scale) :: (Integer, Rational)
        (whole, part) = scaled `divMod` scale
        digits = T.dropWhileEnd (== '0') (T.justifyRight places '0' (T.show part))
        fraction = if T.null digits then "" else "." <> digits


sayListHeading :: Language -> Text -> Text
sayListHeading lang p0 = listHeading (localeOf lang) p0


sayEmpty :: Language -> Text
sayEmpty lang = empty (localeOf lang)


sayNotFound :: Language -> Text -> Text
sayNotFound lang p0 = notFound (localeOf lang) p0


sayCandidates :: Language -> Text -> Text
sayCandidates lang p0 = candidates (localeOf lang) p0


-- | 引数：counterparty・id・title
sayCandidate :: Language -> Text -> Text -> Text -> Text
sayCandidate lang p0 p1 p2 = candidate (localeOf lang) p0 p1 p2


sayNoValue :: Language -> Text
sayNoValue lang = noValue (localeOf lang)


sayColContract :: Language -> Text
sayColContract lang = colContract (localeOf lang)


sayColTitle :: Language -> Text
sayColTitle lang = colTitle (localeOf lang)


sayColCounterparty :: Language -> Text
sayColCounterparty lang = colCounterparty (localeOf lang)


sayColSide :: Language -> Text
sayColSide lang = colSide (localeOf lang)


sayColNext :: Language -> Text
sayColNext lang = colNext (localeOf lang)


sayColPrincipal :: Language -> Text
sayColPrincipal lang = colPrincipal (localeOf lang)


sayColInterest :: Language -> Text
sayColInterest lang = colInterest (localeOf lang)


sayColPayment :: Language -> Text
sayColPayment lang = colPayment (localeOf lang)


sayColBalance :: Language -> Text
sayColBalance lang = colBalance (localeOf lang)


sayColLine :: Language -> Text
sayColLine lang = colLine (localeOf lang)


sayColDue :: Language -> Text
sayColDue lang = colDue (localeOf lang)


sayColBasis :: Language -> Text
sayColBasis lang = colBasis (localeOf lang)


sayLent :: Language -> Text
sayLent lang = lent (localeOf lang)


sayBorrowed :: Language -> Text
sayBorrowed lang = borrowed (localeOf lang)


-- | 引数：id・title
sayTitle :: Language -> Text -> Text -> Text
sayTitle lang p0 p1 = title (localeOf lang) p0 p1


sayCounterparty :: Language -> Text -> Text
sayCounterparty lang p0 = counterparty (localeOf lang) p0


-- | 引数：amount・day・side
sayInception :: Language -> Text -> Text -> Text -> Text
sayInception lang p0 p1 p2 = inception (localeOf lang) p0 p1 p2


-- | 引数：amount・day・side
sayCarriedIn :: Language -> Text -> Text -> Text -> Text
sayCarriedIn lang p0 p1 p2 = carriedIn (localeOf lang) p0 p1 p2


sayRate :: Language -> Text -> Text
sayRate lang p0 = rate (localeOf lang) p0


sayRepayment :: Language -> Text -> Text
sayRepayment lang p0 = repayment (localeOf lang) p0


sayLevelPayment :: Language -> Text -> Text
sayLevelPayment lang p0 = levelPayment (localeOf lang) p0


sayLevelPrincipal :: Language -> Text -> Text
sayLevelPrincipal lang p0 = levelPrincipal (localeOf lang) p0


sayBullet :: Language -> Text
sayBullet lang = bullet (localeOf lang)


sayDues :: Language -> Text -> Text
sayDues lang p0 = dues (localeOf lang) p0


-- | 引数：day・first・holiday・months・times
sayDueRule :: Language -> Text -> Text -> Text -> Int -> Int -> Text
sayDueRule lang p0 p1 p2 p3 p4 = dueRule (localeOf lang) p0 p1 p2 p3 p4


saySameDay :: Language -> Text
saySameDay lang = sameDay (localeOf lang)


sayMonthEnd :: Language -> Text
sayMonthEnd lang = monthEnd (localeOf lang)


sayHolidayKeep :: Language -> Text
sayHolidayKeep lang = holidayKeep (localeOf lang)


sayHolidayPrevious :: Language -> Text
sayHolidayPrevious lang = holidayPrevious (localeOf lang)


sayHolidayNext :: Language -> Text
sayHolidayNext lang = holidayNext (localeOf lang)


sayHolidayInMonth :: Language -> Text
sayHolidayInMonth lang = holidayInMonth (localeOf lang)


-- | 引数：count・rounding・timing
sayConvention :: Language -> Text -> Text -> Text -> Text
sayConvention lang p0 p1 p2 = convention (localeOf lang) p0 p1 p2


-- | 引数：basis・ends・moved
sayDaily :: Language -> Text -> Text -> Text -> Text
sayDaily lang p0 p1 p2 = daily (localeOf lang) p0 p1 p2


sayMonthly :: Language -> Text -> Text
sayMonthly lang p0 = monthly (localeOf lang) p0


sayOver365 :: Language -> Text
sayOver365 lang = over365 (localeOf lang)


sayOverActual :: Language -> Text
sayOverActual lang = overActual (localeOf lang)


sayEndsFirst :: Language -> Text
sayEndsFirst lang = endsFirst (localeOf lang)


sayEndsLast :: Language -> Text
sayEndsLast lang = endsLast (localeOf lang)


sayEndsBoth :: Language -> Text
sayEndsBoth lang = endsBoth (localeOf lang)


sayEndsNeither :: Language -> Text
sayEndsNeither lang = endsNeither (localeOf lang)


sayCountToMoved :: Language -> Text
sayCountToMoved lang = countToMoved (localeOf lang)


sayCountToOriginal :: Language -> Text
sayCountToOriginal lang = countToOriginal (localeOf lang)


sayArrears :: Language -> Text
sayArrears lang = arrears (localeOf lang)


sayAdvance :: Language -> Text
sayAdvance lang = advance (localeOf lang)


sayRoundDown :: Language -> Text
sayRoundDown lang = roundDown (localeOf lang)


sayRoundUp :: Language -> Text
sayRoundUp lang = roundUp (localeOf lang)


sayRoundHalfUp :: Language -> Text
sayRoundHalfUp lang = roundHalfUp (localeOf lang)


sayRoundHalfEven :: Language -> Text
sayRoundHalfEven lang = roundHalfEven (localeOf lang)


sayRecordedIn :: Language -> Text -> Text
sayRecordedIn lang p0 = recordedIn (localeOf lang) p0


sayEvidence :: Language -> Text -> Text
sayEvidence lang p0 = evidence (localeOf lang) p0


sayNoEvidence :: Language -> Text
sayNoEvidence lang = noEvidence (localeOf lang)


sayChanges :: Language -> Text
sayChanges lang = changes (localeOf lang)


-- | 引数：change・day・reason・tx
sayChangeLine :: Language -> Text -> Text -> Text -> Text -> Text
sayChangeLine lang p0 p1 p2 p3 = changeLine (localeOf lang) p0 p1 p2 p3


sayChangeRate :: Language -> Text -> Text
sayChangeRate lang p0 = changeRate (localeOf lang) p0


sayChangeRepayment :: Language -> Text -> Text
sayChangeRepayment lang p0 = changeRepayment (localeOf lang) p0


sayChangeDues :: Language -> Text -> Text
sayChangeDues lang p0 = changeDues (localeOf lang) p0


-- | 引数：count・rounding
sayChangeInterest :: Language -> Text -> Text -> Text
sayChangeInterest lang p0 p1 = changeInterest (localeOf lang) p0 p1


-- | 引数：amount・effect・interest
sayPrepaid :: Language -> Text -> Text -> Text -> Text
sayPrepaid lang p0 p1 p2 = prepaid (localeOf lang) p0 p1 p2


sayKeepPayment :: Language -> Text
sayKeepPayment lang = keepPayment (localeOf lang)


sayReducePayment :: Language -> Text -> Text
sayReducePayment lang p0 = reducePayment (localeOf lang) p0


sayPayNow :: Language -> Text
sayPayNow lang = payNow (localeOf lang)


sayPayNext :: Language -> Text
sayPayNext lang = payNext (localeOf lang)


sayInstallment :: Language -> Int -> Text
sayInstallment lang p0 = installment (localeOf lang) p0


sayOpeningInterest :: Language -> Text
sayOpeningInterest lang = openingInterest (localeOf lang)


sayPrepaymentLine :: Language -> Text
sayPrepaymentLine lang = prepaymentLine (localeOf lang)


-- | 引数：amount・length・rate
saySegment :: Language -> Text -> Text -> Text -> Text
saySegment lang p0 p1 p2 = segment (localeOf lang) p0 p1 p2


sayMonths :: Language -> Int -> Text
sayMonths lang p0 = months (localeOf lang) p0


-- | 引数：n・year
sayDays :: Language -> Text -> Int -> Text
sayDays lang p0 p1 = days (localeOf lang) p0 p1


sayBracketed :: Language -> Text -> Text
sayBracketed lang p0 = bracketed (localeOf lang) p0


-- | 引数：exact・parts・rounding
sayBasis :: Language -> Text -> Text -> Text -> Text
sayBasis lang p0 p1 p2 = basis (localeOf lang) p0 p1 p2


sayNoInterest :: Language -> Text
sayNoInterest lang = noInterest (localeOf lang)


sayUncertainMark :: Language -> Text -> Text
sayUncertainMark lang p0 = uncertainMark (localeOf lang) p0


sayFinished :: Language -> Text
sayFinished lang = finished (localeOf lang)


sayNoteUnmatched :: Language -> Text
sayNoteUnmatched lang = noteUnmatched (localeOf lang)


sayNoteUncertain :: Language -> Text
sayNoteUncertain lang = noteUncertain (localeOf lang)


sayBroken :: Language -> Text -> Text
sayBroken lang p0 = broken (localeOf lang) p0


sayColMayMove :: Language -> Text
sayColMayMove lang = colMayMove (localeOf lang)


-- | 引数：amount・day・interest・principal
sayNextReceived :: Language -> Text -> Text -> Text -> Text -> Text
sayNextReceived lang p0 p1 p2 p3 = nextReceived (localeOf lang) p0 p1 p2 p3


-- | 引数：amount・day・interest・principal
sayNextPaid :: Language -> Text -> Text -> Text -> Text -> Text
sayNextPaid lang p0 p1 p2 p3 = nextPaid (localeOf lang) p0 p1 p2 p3


-- | 引数：balance・beyond・day・within
sayBalanceNow :: Language -> Text -> Text -> Text -> Text -> Text
sayBalanceNow lang p0 p1 p2 p3 = balanceNow (localeOf lang) p0 p1 p2 p3


-- | 引数：count・day
sayEndsOn :: Language -> Int -> Text -> Text
sayEndsOn lang p0 p1 = endsOn (localeOf lang) p0 p1


-- | 引数：amount・before
sayWarnFinal :: Language -> Text -> Text -> Text
sayWarnFinal lang p0 p1 = warnFinal (localeOf lang) p0 p1


-- | 引数：agreed・planned
sayWarnEarly :: Language -> Int -> Int -> Text
sayWarnEarly lang p0 p1 = warnEarly (localeOf lang) p0 p1


-- | 引数：id・warning
sayWarnOf :: Language -> Text -> Text -> Text
sayWarnOf lang p0 p1 = warnOf (localeOf lang) p0 p1


-- | 引数：balance・beyond・side・within
sayTotalOf :: Language -> Text -> Text -> Text -> Text -> Text
sayTotalOf lang p0 p1 p2 p3 = totalOf (localeOf lang) p0 p1 p2 p3


sayPastCount :: Language -> Int -> Text
sayPastCount lang p0 = pastCount (localeOf lang) p0


sayLaterCount :: Language -> Int -> Text
sayLaterCount lang p0 = laterCount (localeOf lang) p0


sayMoreHint :: Language -> Text -> Text
sayMoreHint lang p0 = moreHint (localeOf lang) p0


sayReasonHint :: Language -> Text -> Text
sayReasonHint lang p0 = reasonHint (localeOf lang) p0


-- | 引数：day・interest・line
sayReasonTitle :: Language -> Text -> Text -> Text -> Text
sayReasonTitle lang p0 p1 p2 = reasonTitle (localeOf lang) p0 p1 p2


sayLineNumber :: Language -> Int -> Text
sayLineNumber lang p0 = lineNumber (localeOf lang) p0


sayComputed :: Language -> Text -> Text
sayComputed lang p0 = computed (localeOf lang) p0


-- | 引数：amount・reasons
sayDiffMore :: Language -> Text -> Text -> Text
sayDiffMore lang p0 p1 = diffMore (localeOf lang) p0 p1


-- | 引数：amount・reasons
sayDiffLess :: Language -> Text -> Text -> Text
sayDiffLess lang p0 p1 = diffLess (localeOf lang) p0 p1


sayDiffSame :: Language -> Text
sayDiffSame lang = diffSame (localeOf lang)


-- | 引数：after・before
sayDiffPrincipal :: Language -> Text -> Text -> Text
sayDiffPrincipal lang p0 p1 = diffPrincipal (localeOf lang) p0 p1


-- | 引数：after・before
sayDiffRate :: Language -> Text -> Text -> Text
sayDiffRate lang p0 p1 = diffRate (localeOf lang) p0 p1


-- | 引数：after・before
sayDiffDays :: Language -> Text -> Text -> Text
sayDiffDays lang p0 p1 = diffDays (localeOf lang) p0 p1


sayPeriodDays :: Language -> Text -> Text
sayPeriodDays lang p0 = periodDays (localeOf lang) p0


-- | 引数：days・months
sayPeriodMonths :: Language -> Text -> Int -> Text
sayPeriodMonths lang p0 p1 = periodMonths (localeOf lang) p0 p1


sayRateByTerms :: Language -> Text -> Text
sayRateByTerms lang p0 = rateByTerms (localeOf lang) p0


-- | 引数：day・reason・tx
sayRateByChange :: Language -> Text -> Text -> Text -> Text
sayRateByChange lang p0 p1 p2 = rateByChange (localeOf lang) p0 p1 p2


sayNoPayment :: Language -> Text -> Text
sayNoPayment lang p0 = noPayment (localeOf lang) p0


sayTriedOnly :: Language -> Text
sayTriedOnly lang = triedOnly (localeOf lang)


-- | 日付と曜日。
dayText :: Language -> Day -> Text
dayText lang day = dayOfWeek locale (T.show day) (name locale)
    where
        locale = localeOf lang
        name = case Calendar.dayOfWeek day of
            Monday -> weekday1
            Tuesday -> weekday2
            Wednesday -> weekday3
            Thursday -> weekday4
            Friday -> weekday5
            Saturday -> weekday6
            Sunday -> weekday7


sayBrokenTerms :: Language -> Text
sayBrokenTerms lang = brokenTerms (localeOf lang)


sayTimelineHeading :: Language -> Text
sayTimelineHeading lang = timelineHeading (localeOf lang)


sayTimelineNote :: Language -> Text
sayTimelineNote lang = timelineNote (localeOf lang)


sayProgressLabel :: Language -> Text
sayProgressLabel lang = progressLabel (localeOf lang)


sayProgressValue :: Language -> Text -> Text
sayProgressValue lang p0 = progressValue (localeOf lang) p0


sayEarlierRow :: Language -> Int -> Text
sayEarlierRow lang p0 = earlierRow (localeOf lang) p0


-- | 引数：count・year
sayYearRow :: Language -> Int -> Text -> Text
sayYearRow lang p0 p1 = yearRow (localeOf lang) p0 p1


-- | 引数：day・reason・what
sayChangeRow :: Language -> Text -> Text -> Text -> Text
sayChangeRow lang p0 p1 p2 = changeRow (localeOf lang) p0 p1 p2


sayEarlierDetail :: Language -> Int -> Text
sayEarlierDetail lang p0 = earlierDetail (localeOf lang) p0


-- | 引数：balance・percent
sayYearDetail :: Language -> Text -> Text -> Text
sayYearDetail lang p0 p1 = yearDetail (localeOf lang) p0 p1


sayFoldHint :: Language -> Text
sayFoldHint lang = foldHint (localeOf lang)


sayRecordTitle :: Language -> Text
sayRecordTitle lang = recordTitle (localeOf lang)


sayNoRecord :: Language -> Text
sayNoRecord lang = noRecord (localeOf lang)


sayNoTerms :: Language -> Text -> Text
sayNoTerms lang p0 = noTerms (localeOf lang) p0


sayMarkNext :: Language -> Text
sayMarkNext lang = markNext (localeOf lang)


sayMarkOpen :: Language -> Text
sayMarkOpen lang = markOpen (localeOf lang)


sayMarkClosed :: Language -> Text
sayMarkClosed lang = markClosed (localeOf lang)


sayColStatus :: Language -> Text
sayColStatus lang = colStatus (localeOf lang)


sayStatusPlanned :: Language -> Text
sayStatusPlanned lang = statusPlanned (localeOf lang)


sayStatusNotMatched :: Language -> Text
sayStatusNotMatched lang = statusNotMatched (localeOf lang)


sayStatusAwaits :: Language -> Text
sayStatusAwaits lang = statusAwaits (localeOf lang)


sayStatusPartly :: Language -> Text
sayStatusPartly lang = statusPartly (localeOf lang)


sayStatusPaid :: Language -> Text
sayStatusPaid lang = statusPaid (localeOf lang)


sayStatusReview :: Language -> Text
sayStatusReview lang = statusReview (localeOf lang)


-- | 引数：amount・count・parts
sayPastSummary :: Language -> Text -> Int -> Text -> Text
sayPastSummary lang p0 p1 p2 = pastSummary (localeOf lang) p0 p1 p2


-- | 引数：n・status
sayStatusCount :: Language -> Int -> Text -> Text
sayStatusCount lang p0 p1 = statusCount (localeOf lang) p0 p1


sayStateLine :: Language -> Text -> Text
sayStateLine lang p0 = stateLine (localeOf lang) p0


-- | 引数：interest・principal
sayStillToPay :: Language -> Text -> Text -> Text
sayStillToPay lang p0 p1 = stillToPay (localeOf lang) p0 p1


-- | 引数：amount・purpose
sayBeyondPlan :: Language -> Text -> Text -> Text
sayBeyondPlan lang p0 p1 = beyondPlan (localeOf lang) p0 p1


-- | 引数：basis・day・entry・parts・tx
sayMatchCounts :: Language -> Text -> Text -> Text -> Text -> Text -> Text
sayMatchCounts lang p0 p1 p2 p3 p4 = matchCounts (localeOf lang) p0 p1 p2 p3 p4


-- | 引数：basis・day・entry・parts・tx
sayMatchAwaits :: Language -> Text -> Text -> Text -> Text -> Text -> Text
sayMatchAwaits lang p0 p1 p2 p3 p4 = matchAwaits (localeOf lang) p0 p1 p2 p3 p4


-- | 引数：entry・tx
sayMatchLapsed :: Language -> Text -> Text -> Text
sayMatchLapsed lang p0 p1 = matchLapsed (localeOf lang) p0 p1


-- | 引数：entry・tx
sayMatchUnsupported :: Language -> Text -> Text -> Text
sayMatchUnsupported lang p0 p1 = matchUnsupported (localeOf lang) p0 p1


-- | 引数：amount・purpose
sayPartOf :: Language -> Text -> Text -> Text
sayPartOf lang p0 p1 = partOf (localeOf lang) p0 p1


sayPurposeFees :: Language -> Text
sayPurposeFees lang = purposeFees (localeOf lang)


sayPurposeInterest :: Language -> Text
sayPurposeInterest lang = purposeInterest (localeOf lang)


sayPurposePrincipal :: Language -> Text
sayPurposePrincipal lang = purposePrincipal (localeOf lang)


sayBasisContract :: Language -> Text
sayBasisContract lang = basisContract (localeOf lang)


sayBasisAgreed :: Language -> Text -> Text
sayBasisAgreed lang p0 = basisAgreed (localeOf lang) p0


sayBasisLaw :: Language -> Text -> Text
sayBasisLaw lang p0 = basisLaw (localeOf lang) p0


-- | 引数：amount・day
sayAccruedNow :: Language -> Text -> Text -> Text
sayAccruedNow lang p0 p1 = accruedNow (localeOf lang) p0 p1


-- | 引数：amount・day
sayUnexpiredNow :: Language -> Text -> Text -> Text
sayUnexpiredNow lang p0 p1 = unexpiredNow (localeOf lang) p0 p1


sayWarnLeftBehind :: Language -> Int -> Text
sayWarnLeftBehind lang p0 = warnLeftBehind (localeOf lang) p0


sayNoEntryMatched :: Language -> Text
sayNoEntryMatched lang = noEntryMatched (localeOf lang)


sayColPaidInterest :: Language -> Text
sayColPaidInterest lang = colPaidInterest (localeOf lang)


sayColPaidPrincipal :: Language -> Text
sayColPaidPrincipal lang = colPaidPrincipal (localeOf lang)


sayColEntries :: Language -> Text
sayColEntries lang = colEntries (localeOf lang)


sayMarkPaid :: Language -> Text
sayMarkPaid lang = markPaid (localeOf lang)


sayMarkPartly :: Language -> Text
sayMarkPartly lang = markPartly (localeOf lang)


sayMarkAwaits :: Language -> Text
sayMarkAwaits lang = markAwaits (localeOf lang)


sayMarkNotMatched :: Language -> Text
sayMarkNotMatched lang = markNotMatched (localeOf lang)


sayMarkReview :: Language -> Text
sayMarkReview lang = markReview (localeOf lang)


sayColPlainPrincipal :: Language -> Text
sayColPlainPrincipal lang = colPlainPrincipal (localeOf lang)


sayColPlainInterest :: Language -> Text
sayColPlainInterest lang = colPlainInterest (localeOf lang)


sayColPlainBalance :: Language -> Text
sayColPlainBalance lang = colPlainBalance (localeOf lang)


-- | 引数：first・later
sayWithinPeriod :: Language -> Text -> Text -> Text
sayWithinPeriod lang p0 p1 = withinPeriod (localeOf lang) p0 p1


sayNotRecorded :: Language -> Text
sayNotRecorded lang = notRecorded (localeOf lang)


sayYearPrepaidMark :: Language -> Text
sayYearPrepaidMark lang = yearPrepaidMark (localeOf lang)


sayYearChangedMark :: Language -> Text
sayYearChangedMark lang = yearChangedMark (localeOf lang)


-- | 引数：amount・count
sayYearPrepaid :: Language -> Text -> Int -> Text
sayYearPrepaid lang p0 p1 = yearPrepaid (localeOf lang) p0 p1


sayYearChanged :: Language -> Text -> Text
sayYearChanged lang p0 = yearChanged (localeOf lang) p0


sayWarnDiffer :: Language -> Int -> Text
sayWarnDiffer = warnDiffer . localeOf


sayWarnNewSchedule :: Language -> Int -> Text
sayWarnNewSchedule = warnNewSchedule . localeOf


sayNoStatement :: Language -> Text
sayNoStatement = noStatement . localeOf


sayStatementLine :: Language -> Text -> Text -> Int -> Text -> Text
sayStatementLine = statementLine . localeOf


sayStatementWithdrawn :: Language -> Text -> Text
sayStatementWithdrawn = statementWithdrawn . localeOf


sayNoDifference :: Language -> Text
sayNoDifference = noDifference . localeOf


sayCompareNote :: Language -> Text
sayCompareNote = compareNote . localeOf


sayStatedReason :: Language -> Text -> Int -> Text
sayStatedReason = statedReason . localeOf


sayComputedReason :: Language -> Text -> Text -> Text -> Text -> Text
sayComputedReason = computedReason . localeOf


sayColComputed :: Language -> Text
sayColComputed = colComputed . localeOf


sayColDifference :: Language -> Text
sayColDifference = colDifference . localeOf


sayColBalanceDifference :: Language -> Text
sayColBalanceDifference = colBalanceDifference . localeOf


sayColStatedBy :: Language -> Text
sayColStatedBy = colStatedBy . localeOf


sayColPrincipalDifference :: Language -> Text
sayColPrincipalDifference = colPrincipalDifference . localeOf


sayColInterestDifference :: Language -> Text
sayColInterestDifference = colInterestDifference . localeOf


-- | 符号を付けた差。同じなら 0。
signedText :: Integer -> Text
signedText n = (if n > 0 then "+" else if n < 0 then "-" else "") <> groupDigits (abs n)
