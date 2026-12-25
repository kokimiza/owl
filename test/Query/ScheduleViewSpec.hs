-- | 返済の予定の読み取りモデル（設計書 6.34.5）。
module Query.ScheduleViewSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Calendar (Day)
import Data.UUID.Types (fromWords)
import Test.Hspec

import Domain.Contract
import Domain.Contract.Schedule
import Domain.Deadline (bankBusinessDay)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Money (..), Positive, RoundingMethod (..), mkPositive)
import Query.ScheduleView
import Support.Fixtures
import Support.History (History (..), richHistory)


viewsAt :: Day -> Maybe Day -> IO [ScheduleView]
viewsAt today asOf = do
    history <- richHistory
    pure
        ( scheduleViews
            today
            asOf
            [(header, toList events) | (header, events) <- historyTxs history]
            (historyState history)
        )


loanAt :: Day -> Maybe Day -> IO ScheduleView
loanAt today asOf = viewsAt today asOf >>= expectSingle
    where
        expectSingle = \case
            [view] -> pure view
            views -> fail ("expected one loan, got " <> show (length views))


-- 見本：100 万円を 2027-01-31 に貸し、月末ごとに 25 万円。2027-03-01 に利率を変え、2027-03-31 に 10 万円を繰上返済
spec :: Spec
spec = describe "6.34.5 返済の予定" $ do
    it
        "FR-SCH-009 answers when and how much the next payment is, counting a payment due today as unpaid"
        $ do
            onDue <- loanAt (day 2027 2 28) Nothing
            fmap (\l -> (dueOn l, paymentOf l)) (nextLine onDue) `shouldBe` Just (day 2027 2 28, yen 252800)
            plannedBalance onDue `shouldBe` Just (yen 1000000)
            nextDay <- loanAt (day 2027 3 1) Nothing
            fmap dueOn (nextLine nextDay) `shouldBe` Just (day 2027 3 31)
            plannedBalance nextDay `shouldBe` Just (yen 750000)
    it "does not show a balance before the loan is made, or a payment after the last one" $ do
        early <- loanAt (day 2027 1 30) Nothing
        plannedBalance early `shouldBe` Nothing
        late <- loanAt (day 2028 1 1) Nothing
        (nextLine late, plannedBalance late, principalDue late)
            `shouldBe` (Nothing, Just (yen 0), Just (yen 0, yen 0))
    it "FR-SCH-009 splits the principal at one year from the reference day, that day included" $ do
        split <- loanAt (day 2026 5 31) Nothing
        principalDue split `shouldBe` Just (yen 1000000, yen 0)
        earlier <- loanAt (day 2026 5 30) Nothing
        fmap (minor . snd) (principalDue earlier) `shouldBe` Just 150000
    it "PS3 as of a past day, uses only the changes in effect by then" $ do
        now <- loanAt (day 2027 12 31) Nothing
        length (viewAmendments now) `shouldBe` 2
        past <- loanAt (day 2027 12 31) (Just (day 2027 2 28))
        length (viewAmendments past) `shouldBe` 0
        viewReference past `shouldBe` day 2027 2 28
        fmap length (viewLines past) `shouldBe` Right 4
        between <- loanAt (day 2027 12 31) (Just (day 2027 3 1))
        length (viewAmendments between) `shouldBe` 1
    it "FR-TRC-013 names the transaction that recorded the terms and each change" $ do
        view <- loanAt (day 2027 2 1) Nothing
        let
            recorded = viewAgreedIn view : map viewAmendedIn (viewAmendments view)
        all isJust recorded `shouldBe` True
        length (foldr (\x seen -> if x `elem` seen then seen else x : seen) [] recorded) `shouldBe` 3
    it "finds a loan by part of its title" $ do
        views <- viewsAt (day 2027 2 1) Nothing
        length (matchingSchedules "運転資金" views) `shouldBe` 1
        length (matchingSchedules "設備" views) `shouldBe` 0
    describe "FR-SCH-002 注意と理由" $ do
        it "warns that the last payment swells when the rate rises but the payment does not" $ do
            let
                raised = loanOf (LevelPayment (jpy 91856)) 420 [RateRaised]
            [ (minor (paymentOf final), minor (paymentOf former))
              | FinalPaymentLarger final former <- scheduleWarnings raised
              ]
                `shouldBe` [(2718708, 91856)]
            scheduleWarnings (loanOf (LevelPayment (jpy 91856)) 420 []) `shouldBe` []
        it "does not warn about the last payment when the principal is due at maturity" $
            scheduleWarnings (loanOf Bullet 12 []) `shouldBe` []
        it
            "warns that a loan ends before its agreed number of payments, unless a prepayment was meant to shorten it"
            $ do
                scheduleWarnings (loanOf (LevelPrincipal (jpy 10000000)) 12 []) `shouldBe` [EndsEarlier 3 12]
                scheduleWarnings (loanOf (LevelPrincipal (jpy 2500000)) 12 [Shortened]) `shouldBe` []
        it "explains why the interest differs from the payment before, and which change set the rate" $ do
            view <- loanAt (day 2027 3 1) Nothing
            let
                explained = map (explainPayment view) (either (const []) id (viewLines view))
                numbered n = [e | e <- explained, lineKey (explainedLine e) == Installment n]
            map explainedPrevious (numbered 1) `shouldBe` [Nothing]
            concatMap explainedDifferences (numbered 1) `shouldBe` []
            [d | d@(PeriodDiffers _ _) <- concatMap explainedDifferences (numbered 2)]
                `shouldBe` [PeriodDiffers (0, 28) (0, 31)]
            [d | d@(PrincipalDiffers _ _) <- concatMap explainedDifferences (numbered 2)]
                `shouldBe` [PrincipalDiffers [yen 1000000] [yen 750000]]
            map (isJust . explainedRateChange) (numbered 1 <> numbered 2) `shouldBe` [False, True]


data Event = RateRaised | Shortened
    deriving stock Eq


jpy :: Integer -> Positive
jpy = assured . either (const Nothing) Just . mkPositive . yen


-- | 3,000 万円を年 1.5% で 2022-04-28 から月ごとに返す。
loanOf :: RepaymentMethod -> Int -> [Event] -> ScheduleView
loanOf method times happened =
    ScheduleView {
        viewContract = assured (listToMaybe (findAllContracts registered))
        , viewCounterpartyName = Nothing
        , viewTerms = terms
        , viewAgreedIn = Nothing
        , viewAmendments = map (`AmendmentView` Nothing) changes
        , viewReference = day 2026 12 25
        , viewLines = deriveSchedule bankBusinessDay terms (map recordedAmendment changes)
        }
    where
        registered = applyEvent emptyContracts (ContractRegistered (Id (fromWords 1 2 3 4)) content)
        content = ContractInput "借入" LoanContract Nothing (day 2022 4 28) Nothing NoRenewal 0 Nothing Nothing
        changes =
            [ RecordedAmendment (TermsAmended (day 2026 10 1) (ChangeRate (19 / 1000))) why
            | RateRaised `elem` happened
            ]
                <> [ RecordedAmendment
                        (PrincipalPrepaid (day 2022 6 1) (Prepayment (jpy 10000000) KeepPayment PayOnNextDue))
                        why
                   | Shortened `elem` happened
                   ]
        terms =
            FinancingTerms {
                side = Borrowed
                , opening = AtInception (day 2022 4 28) (jpy 30000000)
                , rates = (day 2022 4 28, 15 / 1000) :| []
                , repayment = method
                , dueDates = DueDateRule (day 2022 5 27) SameDayOfMonth 1 times NextBusinessDay
                , interest = InterestConvention (Daily OverActualYear ExcludeFirstDay CountToMovedDate) InArrears Down
                }
