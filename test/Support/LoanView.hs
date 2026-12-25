-- | 計算済みの返済の予定の見本（帳簿を作らずに、読み取りモデルから先を確かめる）。
module Support.LoanView (LoanEvent (..), loanWith, thirtyFiveYearLoan, oneYearLoan, jpy) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip, fromGregorian)
import Data.UUID.Types (fromWords)

import Data.Map.Strict qualified as Map

import Domain.Contract
import Domain.Contract.Schedule
import Domain.Deadline (bankBusinessDay)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Positive, RoundingMethod (..), mkPositive)
import Query.ScheduleView
import Support.Fixtures (assured, why, yen)


jpy :: Integer -> Positive
jpy = assured . either (const Nothing) Just . mkPositive . yen


-- | 契約したあとに起きたこと。
data LoanEvent = RateRaised | Shortened | Agreed Amendment
    deriving stock Eq


-- | 毎月 91,856 円で 35 年。利率だけが上がると、最終回が膨らむ。
thirtyFiveYearLoan :: [LoanEvent] -> ScheduleView
thirtyFiveYearLoan = loanWith (LevelPayment (jpy 91856)) 420


-- | 借りた日から見た、1 年で返す借入。
oneYearLoan :: [LoanEvent] -> ScheduleView
oneYearLoan happened =
    (loanFrom (fromGregorian 2026 5 28) (LevelPayment (jpy 2520000)) 12 happened) {
        viewReference = fromGregorian 2026 5 28
        }


-- | 2022-04-28 に借りた 3,000 万円を、2026-12-25 に見る。
loanWith :: RepaymentMethod -> Int -> [LoanEvent] -> ScheduleView
loanWith = loanFrom (fromGregorian 2022 4 28)


-- | 3,000 万円を年 1.5% で借り、翌月から月ごとに返す。
loanFrom :: Day -> RepaymentMethod -> Int -> [LoanEvent] -> ScheduleView
loanFrom from method times happened =
    ScheduleView {
        viewContract = assured (listToMaybe (findAllContracts registered))
        , viewCounterpartyName = Nothing
        , viewTerms = terms
        , viewAgreedIn = Nothing
        , viewAmendments = map (`AmendmentView` Nothing) changes
        , viewReference = fromGregorian 2026 12 25
        , viewLines = deriveSchedule bankBusinessDay terms (map recordedAmendment changes)
        , viewMatches = Map.empty
        , viewStatements = []
        , viewSuperseded = []
        , viewPosition = Nothing
        }
    where
        registered = applyEvent emptyContracts (ContractRegistered (Id (fromWords 1 2 3 4)) content)
        content = ContractInput "借入" LoanContract Nothing from Nothing NoRenewal 0 Nothing Nothing
        changes =
            [ RecordedAmendment (TermsAmended (fromGregorian 2026 10 1) (ChangeRate (19 / 1000))) why
            | RateRaised `elem` happened
            ]
                <> [ RecordedAmendment
                        (PrincipalPrepaid (fromGregorian 2022 6 1) (Prepayment (jpy 10000000) KeepPayment PayOnNextDue))
                        why
                   | Shortened `elem` happened
                   ]
                <> [RecordedAmendment amendment why | Agreed amendment <- happened]
        terms =
            FinancingTerms {
                side = Borrowed
                , opening = AtInception from (jpy 30000000)
                , rates = (from, 15 / 1000) :| []
                , repayment = method
                , dueDates =
                    DueDateRule (addGregorianMonthsClip 1 (addDays (-1) from)) SameDayOfMonth 1 times NextBusinessDay
                , interest = InterestConvention (Daily OverActualYear ExcludeFirstDay CountToMovedDate) InArrears Down
                }
