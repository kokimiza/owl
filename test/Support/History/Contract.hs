-- | 契約・前払の期間配分・貸付の Tx。賃貸借と貸付を返す。
module Support.History.Contract
    ( contractSteps
    )
where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Contract.AccrueInterest (accrueInterest)
import Application.Command.Contract.AgreeTerms (agreeTerms)
import Application.Command.Contract.AmendTerms (amendTerms)
import Application.Command.Contract.ApportionAmount (apportionAmount)
import Application.Command.Contract.ChangeContract (changeContract)
import Application.Command.Contract.EndApportionment (endApportionment)
import Application.Command.Contract.MatchPayment (matchPayment)
import Application.Command.Contract.RecordPrepayment (recordPrepayment)
import Application.Command.Contract.RegisterContract (registerContract)
import Application.Command.Contract.RetractApportionment (retractApportionment)
import Application.Command.Contract.SettlePayment (settlePayment)
import Application.Command.Contract.TerminateContract (terminateContract)
import Application.Command.Contract.UnmatchPayment (unmatchPayment)
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Port.Contract.AccrueInterest (AccrueInterestRequest (..))
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.AmendTerms
import Application.Port.Contract.ApportionAmount
import Application.Port.Contract.ChangeContract
import Application.Port.Contract.EndApportionment
import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.MatchPayment (MatchPaymentRequest (..))
import Application.Port.Contract.RecordPrepayment
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.RetractApportionment
import Application.Port.Contract.SettlePayment
    ( AmountPaid (..)
    , SettlePaymentRequest (..)
    , responseSettlingEntry
    )
import Application.Port.Contract.SettlementInput (BasisChoice (..))
import Application.Port.Contract.TerminateContract
import Application.Port.Contract.TermsInput (ChangeInput (..))
import Application.Port.Contract.UnmatchPayment (UnmatchPaymentRequest (..))
import Application.Port.Period.AddFiscalYear
import Application.Port.Policy.AdoptPolicyVersion
import Domain.Contract
import Domain.Contract.Apportionment (ApportionmentBasis (..), ApportionmentSide (..))
import Domain.Contract.Schedule
    ( LineKey (..)
    , PrepaymentInterest (..)
    )
import Domain.Contract.Settlement (SettlementPurpose (..))
import Domain.Shared.Money (Currency (JPY), Money (..), RoundingMethod (Down, Up))
import Support.History.Recorder
import Support.Loan (loanContent, loanTerms)


contractSteps :: Recorder -> IO (Text, Text)
contractSteps r = do
    -- 契約台帳（登録・変更・解約）
    lease <-
        responseContract <$> commit r "register contract" \e s ->
            registerContract e s (RegisterContractRequest leaseInput)
    _ <- commit r "change contract" \e s ->
        changeContract
            e
            s
            (ChangeContractRequest lease leaseInput {cciNoticeDays = 60} "申出期限の訂正")
    _ <- commit r "terminate contract" \e s ->
        terminateContract
            e
            s
            (TerminateContractRequest lease (fromGregorian 2027 12 31) "移転のため解約")

    -- 前払の期間配分（登録・途中の解約・取消）
    let
        premium =
            ApportionAmountRequest
                lease
                PaidInAdvance
                120000
                (fromGregorian 2027 4 1)
                (fromGregorian 2028 3 31)
                ByCalendarMonth
                Down
    _ <- commit r "apportion amount" \e s -> apportionAmount e s premium
    _ <- commit r "end apportionment" \e s ->
        endApportionment e s (EndApportionmentRequest lease 1 (fromGregorian 2027 12 31) 25000 "移転のため解約")
    _ <- commit r "apportion again" \e s ->
        apportionAmount
            e
            s
            premium {
                aaSide = ReceivedInAdvance
                , aaTo = fromGregorian 2027 4 20
                , aaBasis = ByDay
                , aaRounding = Up
                }
    _ <- commit r "retract apportionment" \e s ->
        retractApportionment e s (RetractApportionmentRequest lease 2 "二重に登録")

    -- 貸付の条件（登録・変更・繰上返済）
    loan <-
        responseContract <$> commit r "register loan contract" \e s ->
            registerContract e s (RegisterContractRequest loanContent)
    _ <- commit r "agree terms" \e s -> agreeTerms e s (AgreeTermsRequest loan loanTerms)
    _ <- commit r "amend terms" \e s ->
        amendTerms e s (AmendTermsRequest loan (fromGregorian 2027 3 1) (NewRate (2 / 100)) "利率の見直し")
    _ <- commit r "record prepayment" \e s ->
        recordPrepayment e s $
            RecordPrepaymentRequest loan (fromGregorian 2027 3 31) 100000 Nothing PayWithPrepayment "資金に余裕"
    settling <-
        responseSettlingEntry <$> commit r "settle payment" \e s ->
            settlePayment e s $
                SettlePaymentRequest
                    loan
                    (Installment 1)
                    (fromGregorian 2027 2 28)
                    "1012"
                    [(Interest, "4102"), (Principal, "1022")]
                    AllOwed
                    Nothing
    _ <- commit r "unmatch payment" \e s ->
        unmatchPayment e s (UnmatchPaymentRequest loan (Installment 1) settling "回の選び間違い")
    _ <- commit r "match payment" \e s ->
        matchPayment
            e
            s
            (MatchPaymentRequest loan (Installment 1) settling [(Interest, 1, 2800)] (Agreement "利息だけを先に受け取る合意"))
    _ <- commit r "accrue interest" \e s ->
        accrueInterest
            e
            s
            ( AccrueInterestRequest
                loan
                (fromGregorian 2027 3 15)
                "4102"
                "1022"
                (Just (fromGregorian 2027 3 16))
                Nothing
            )
    _ <- commit r "add fiscal year" \e s ->
        addFiscalYear e s (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31))
    _ <- commit r "adopt policy" \e s ->
        adoptPolicyVersion
            e
            s
            (AdoptPolicyVersionRequest Prospective (fromGregorian 2027 7 1) Nothing (Just 200000) "資産計上基準の見直し")
    pure (lease, loan)


leaseInput :: ContractContentInput
leaseInput =
    ContractContentInput {
        cciTitle = "事務所の賃貸借"
        , cciKind = LeaseContract
        , cciCounterparty = Nothing
        , cciStartsOn = fromGregorian 2027 4 1
        , cciEndsOn = Just (fromGregorian 2029 3 31)
        , cciRenewal = AutoRenewal 24
        , cciNoticeDays = 90
        , cciPayment = Just (PaymentTerms (Money JPY 120000) (BillingCycle 1) (fromGregorian 2027 4 30))
        , cciNote = Nothing
        }
