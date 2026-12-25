-- | 貸付の契約と返済の条件の入力の見本。
module Support.Loan (loanContent, loanTerms, statedConvention) where

import Data.Time.Calendar (fromGregorian)

import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.TermsInput
import Domain.Contract (ContractKind (..), RenewalTerms (..))
import Domain.Contract.Schedule
import Domain.Shared.Money (RoundingMethod (..))


loanContent :: ContractContentInput
loanContent =
    ContractContentInput {
        cciTitle = "運転資金の貸付"
        , cciKind = LoanContract
        , cciCounterparty = Nothing
        , cciStartsOn = fromGregorian 2027 1 31
        , cciEndsOn = Nothing
        , cciRenewal = NoRenewal
        , cciNoticeDays = 0
        , cciPayment = Nothing
        , cciNote = Nothing
        }


statedConvention :: InterestConvention
statedConvention = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down


-- | 100 万円を年 3.65%（1 日 100 円）で、月末ごとに 4 回で返す。
loanTerms :: TermsInput
loanTerms =
    TermsInput {
        tiSide = Lent
        , tiCarriedIn = False
        , tiOpeningOn = fromGregorian 2027 1 31
        , tiPrincipal = 1000000
        , tiRate = 365 / 10000
        , tiRepayment = LevelPrincipalOf 250000
        , tiDueDates = DueDateRule (fromGregorian 2027 2 28) EndOfMonth 1 4 KeepDueDate
        , tiConvention = StatedConvention statedConvention
        }
