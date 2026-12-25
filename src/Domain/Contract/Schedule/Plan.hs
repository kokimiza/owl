-- | 条件と変更から、期日の順に予定を組み立てる。
module Domain.Contract.Schedule.Plan
    ( openingProgress
    , Timeline
    , planFrom
    , nextStep
    , installment
    , interestAhead
    , amend
    )
where

import Data.List.NonEmpty (toList)
import Data.Time.Calendar (Day)

import Domain.Contract.Schedule.Accrual
import Domain.Contract.Schedule.DueDate
import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Terms
import Domain.Contract.Schedule.Validation
import Domain.Shared.Money
import Domain.Shared.Validation (toEither)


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
