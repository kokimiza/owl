-- | これから起きると分かっている入出金（設計書 6.24.7.1、PS8）。
module Domain.Book.PlannedCashSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Book.PlannedCash
import Domain.Contract
import Domain.Contract.Schedule hiding (EndOfMonth)
import Domain.Contract.Settlement
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry (Origin (..))
import Domain.Management hiding (Schedule)
import Domain.Management.Tags (Occurrence (..), RecurringId, emptyLineTags)
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.Money (RoundingMethod (..), functionalMoney)
import Support.Fixtures (day, mkId, pos, reason)
import Support.ManagementFixtures

import Domain.Contract.Schedule qualified as Schedule
import Domain.Management qualified as Management


cash, receivable, payable, rent, sales, lent :: AccountId
cash = mkId 1
receivable = mkId 3
payable = mkId 4
rent = mkId 5
sales = mkId 6
lent = mkId 7


chart :: [DomainEvent]
chart =
    concat
        [ accountEvents 1 "1011" "現金" Asset False
        , accountEvents 3 "1021" "売掛金" Asset True
        , accountEvents 4 "2011" "買掛金" Liability True
        , accountEvents 5 "5113" "地代家賃" Expense False
        , accountEvents 6 "4001" "売上高" Income False
        , accountEvents 7 "1151" "貸付金" Asset False
        ]


rec1 :: RecurringId
rec1 = mkId 50


loanId, leaseId :: ContractId
loanId = mkId 60
leaseId = mkId 61


recurring :: Maybe ContractId -> [(AccountId, Side, Maybe Integer)] -> DomainEvent
recurring contract lines' =
    ManagementEvent $
        RecurringRegistered
            rec1
            RecurringInput {
                riDescription = "毎月"
                , riTemplate = case [TemplateLine a Nothing Nothing s (pos <$> n) | (a, s, n) <- lines'] of
                    l : ls -> Right (l :| ls)
                    [] -> Left (mkId 99)
                , riSchedule = Management.Monthly Management.EndOfMonth
                , riAmounts = []
                , riStartsOn = day 2027 1 1
                , riEndsOn = Nothing
                , riContract = contract
                }


rentPaid :: [(AccountId, Side, Maybe Integer)]
rentPaid = [(rent, Debit, Just 100), (cash, Credit, Just 100)]


contractOf :: ContractId -> Text -> Maybe PaymentTerms -> DomainEvent
contractOf i title payment =
    ContractEvent $
        ContractRegistered
            i
            (ContractInput title LoanContract Nothing (day 2027 1 31) Nothing NoRenewal 0 payment Nothing)


-- | 100 万円を、利息なしで月末ごとに 4 回。
terms :: FinancingSide -> FinancingTerms
terms lending =
    FinancingTerms {
        side = lending
        , opening = AtInception (day 2027 1 31) (pos 1000000)
        , rates = (day 2027 1 31, 0) :| []
        , repayment = LevelPrincipal (pos 250000)
        , dueDates = DueDateRule (day 2027 2 28) Schedule.EndOfMonth 1 4 KeepDueDate
        , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
        }


loan :: FinancingSide -> [DomainEvent]
loan lending = [contractOf loanId "貸付" Nothing, ContractEvent (ContractTermsAgreed loanId (terms lending))]


planOn :: Day -> Day -> [DomainEvent] -> PlannedCash
planOn from end events = derivePlannedCash from end (stateOf (chart <> events) :: BookState)


flows :: PlannedCash -> [(Day, Integer)]
flows plan = [(plannedOn f, plannedAmount f) | f <- plannedFlows plan]


-- | 定期取引の回から作った仕訳。
fromOccurrence :: Int -> Day -> Day -> Bool -> Integer -> [DomainEvent]
fromOccurrence n on booked posted amount =
    entryEventsWithOrigin
        n
        booked
        "家賃"
        (FromRecurrence (Occurrence rec1 on))
        posted
        [(rent, Debit, amount, emptyLineTags), (cash, Credit, amount, emptyLineTags)]


spec :: Spec
spec = describe "6.24.7.1 derivePlannedCash" do
    describe "FR-MGT-003 FR-MGT-007 recurring transactions" do
        it "counts the cash of each occurrence from the origin to the end, both included" do
            let
                plan = planOn (day 2027 1 31) (day 2027 3 31) [recurring Nothing rentPaid]
            flows plan `shouldBe` [(day 2027 1 31, -100), (day 2027 2 28, -100), (day 2027 3 31, -100)]
            map plannedBy (plannedFlows plan) `shouldBe` replicate 3 (PlannedByRecurring rec1)
            uncounted plan `shouldBe` []
        it "leaves out an occurrence already posted, and says how many before the origin have no record" do
            let
                plan =
                    planOn
                        (day 2027 4 1)
                        (day 2027 4 30)
                        (recurring Nothing rentPaid : fromOccurrence 70 (day 2027 2 28) (day 2027 2 28) True 100)
            flows plan `shouldBe` [(day 2027 4 30, -100)]
            uncounted plan `shouldBe` [PastWithoutRecord (PlannedByRecurring rec1) 2]
        it "does not count twice an occurrence posted on the day of the origin" do
            let
                plan =
                    planOn
                        (day 2027 1 31)
                        (day 2027 1 31)
                        (recurring Nothing rentPaid : fromOccurrence 70 (day 2027 1 31) (day 2027 1 31) True 100)
            plan `shouldBe` mempty
        it "still counts, as planned, an occurrence whose entry is dated after the origin" do
            let
                plan =
                    planOn
                        (day 2027 1 1)
                        (day 2027 1 31)
                        (recurring Nothing rentPaid : fromOccurrence 70 (day 2027 1 31) (day 2027 1 31) True 130)
            flows plan `shouldBe` [(day 2027 1 31, -100)]
        it "counts a draft with its own amount, from the origin when its day has passed" do
            let
                plan =
                    planOn
                        (day 2027 2 10)
                        (day 2027 2 20)
                        (recurring Nothing rentPaid : fromOccurrence 70 (day 2027 1 31) (day 2027 1 31) False 130)
            flows plan `shouldBe` [(day 2027 2 10, -130)]
            uncounted plan `shouldBe` []
        it "says how many occurrences have no amount, instead of guessing" do
            let
                plan =
                    planOn
                        (day 2027 2 1)
                        (day 2027 3 31)
                        [recurring Nothing [(rent, Debit, Nothing), (cash, Credit, Nothing)]]
            (flows plan, uncounted plan)
                `shouldBe` ([], [PastWithoutRecord (PlannedByRecurring rec1) 1, AmountUndecided rec1 2])
        it "turns a sale on credit into a receivable, and a purchase into a payable, not into cash" do
            let
                claimsOf lines' =
                    let
                        plan = planOn (day 2027 1 31) (day 2027 1 31) [recurring Nothing lines']
                    in
                        (flows plan, [(arisesOn c, claimAmount c) | c <- plannedClaims plan])
            claimsOf [(receivable, Debit, Just 500), (sales, Credit, Just 500)]
                `shouldBe` ([], [(day 2027 1 31, 500)])
            claimsOf [(rent, Debit, Just 80), (payable, Credit, Just 80)]
                `shouldBe` ([], [(day 2027 1 31, -80)])
        it "leaves the collection of a receivable to the receivable itself" do
            let
                plan lines' = planOn (day 2027 1 31) (day 2027 1 31) [recurring Nothing lines']
            plan [(cash, Debit, Just 500), (receivable, Credit, Just 500)] `shouldBe` mempty
            plan [(payable, Debit, Just 80), (cash, Credit, Just 80)] `shouldBe` mempty
            -- 売掛金の回収 500 と、手数料を引いた入金 490：残りの 10 だけが新しい現金の動き
            flows (plan [(cash, Debit, Just 490), (rent, Debit, Just 10), (receivable, Credit, Just 500)])
                `shouldBe` [(day 2027 1 31, -10)]
    describe "FR-SCH-009 contract schedules" do
        it "receives the repayments of a loan given, and pays those of a loan taken" do
            let
                paidBy lending = flows (planOn (day 2027 3 31) (day 2027 12 31) (loan lending))
            paidBy Lent `shouldBe` [(day 2027 3 31, 250000), (day 2027 4 30, 250000), (day 2027 5 31, 250000)]
            paidBy Borrowed `shouldBe` [(d, negate n) | (d, n) <- paidBy Lent]
        it "counts the loan itself only when it is still to be drawn" do
            let
                drawnFrom origin = take 1 (flows (planOn origin (day 2027 2 27) (loan Borrowed)))
            drawnFrom (day 2027 1 30) `shouldBe` [(day 2027 1 31, 1000000)]
            drawnFrom (day 2027 1 31) `shouldBe` []
        it "does not say whether a payment before the origin was made" do
            uncounted (planOn (day 2027 4 1) (day 2027 4 1) (loan Lent))
                `shouldBe` [PastWithoutRecord (PlannedByContract loanId) 2]
        it "PS8 leaves out what an entry posted by the origin has already paid, not a later one" do
            let
                paidOnDay on =
                    postedEntryEvents
                        80
                        on
                        "返済"
                        [(cash, Debit, 100000, emptyLineTags), (lent, Credit, 100000, emptyLineTags)]
                        <> [ ContractEvent $
                                SettlementAssigned
                                    loanId
                                    ( Settlement
                                        (Installment 1)
                                        (mkId 80)
                                        (SettlementPart Principal 2 (pos 100000) :| [])
                                        AgreedInContract
                                    )
                           ]
                plan on = flows (planOn (day 2027 2 27) (day 2027 2 28) (loan Lent <> paidOnDay on))
            plan (day 2027 2 27) `shouldBe` [(day 2027 2 28, 150000)]
            plan (day 2027 2 28) `shouldBe` [(day 2027 2 28, 250000)]
        it
            "PS8 counts a payment booked by a linked recurring transaction once, on the side of the schedule"
            do
                let
                    repaid = [(cash, Debit, Just 250000), (lent, Credit, Just 250000)]
                    both link = planOn (day 2027 2 1) (day 2027 2 28) (loan Lent <> [recurring link repaid])
                flows (both (Just loanId)) `shouldBe` [(day 2027 2 28, 250000)]
                uncounted (both (Just loanId)) `shouldBe` []
                length (flows (both Nothing)) `shouldBe` 2
        it "stops at the day the contract was terminated" do
            let
                ended = ContractEvent (ContractTerminated loanId (day 2027 3 31) (reason "期限前の完済"))
            map fst (flows (planOn (day 2027 3 1) (day 2027 12 31) (loan Lent <> [ended])))
                `shouldBe` [day 2027 3 31]
        it "leaves a fixed payment to the recurring transaction linked to it, and names one without a link" do
            let
                lease =
                    contractOf
                        leaseId
                        "賃貸借"
                        (Just (regularPayment (day 2027 1 31) (functionalMoney 100) Nothing Nothing))
                plan link = planOn (day 2027 1 31) (day 2027 1 31) [lease, recurring link rentPaid]
            (flows (plan (Just leaseId)), uncounted (plan (Just leaseId)))
                `shouldBe` ([(day 2027 1 31, -100)], [])
            uncounted (plan Nothing) `shouldBe` [PaymentWithoutRecurring leaseId]
