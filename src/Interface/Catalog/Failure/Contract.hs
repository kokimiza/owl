{-# LANGUAGE TemplateHaskell #-}

{- | 文言：契約と返済の条件の規則による拒否（11.5, UX-012, 付録 D の E-CTR・E-SCH）。
文言の正本は @messages/failure/contract/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Contract (contractExplanation) where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Contract (ContractError (..))
import Domain.Contract.Apportionment (ApportionmentError (..))
import Domain.Contract.CounterpartySchedule (CounterpartyScheduleError (..))
import Domain.Contract.Purpose (SettlementPurpose (..))
import Domain.Contract.Schedule (LineKey (..), ScheduleError (..), ScheduleItem (..))
import Domain.Contract.Settlement (SettlementError (..))
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (functionalMoney)
import Interface.Catalog.Failure (Explanation (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/contract"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 契約の規則による拒否の説明。@nameOf@ は拒否した規則の名前（構成子）を返し、付録 D のコードを引く。
contractExplanation
    :: Language
    -> (ContractError -> Text)
    -> (ScheduleError -> Text)
    -> (SettlementError -> Text)
    -> (ApportionmentError -> Text)
    -> (CounterpartyScheduleError -> Text)
    -> ContractError
    -> Maybe Explanation
contractExplanation lang nameOf scheduleNameOf settlementNameOf apportionmentNameOf statedNameOf problem =
    (\(code, _) -> Explanation code what why fix) <$> findRuleCode name
    where
        (what, why, fix) = contractText lang problem
        name = case problem of
            TermsRejected e -> scheduleNameOf e
            SettlementRejected e -> settlementNameOf e
            ApportionmentRejected e -> apportionmentNameOf e
            CounterpartyScheduleRejected e -> statedNameOf e
            _ -> nameOf problem


contractText :: Language -> ContractError -> (Text, Text, Text)
contractText lang = \case
    DuplicateContractId _ -> (duplicateContractIdWhat locale, duplicateContractIdWhy locale, duplicateContractIdFix locale)
    ContractNotFound i ->
        (contractNotFoundWhat locale (displayId i), contractNotFoundWhy locale, contractNotFoundFix locale)
    BlankContractTitle -> (blankContractTitleWhat locale, blankContractTitleWhy locale, blankContractTitleFix locale)
    ContractCounterpartyNotFound i ->
        ( contractCounterpartyNotFoundWhat locale (displayId i)
        , contractCounterpartyNotFoundWhy locale
        , contractCounterpartyNotFoundFix locale
        )
    InvalidContractDates ->
        (invalidContractDatesWhat locale, invalidContractDatesWhy locale, invalidContractDatesFix locale)
    InvalidNoticeDays -> (invalidNoticeDaysWhat locale, invalidNoticeDaysWhy locale, invalidNoticeDaysFix locale)
    InvalidRenewalMonths ->
        (invalidRenewalMonthsWhat locale, invalidRenewalMonthsWhy locale, invalidRenewalMonthsFix locale)
    InvalidPaymentTerms -> (invalidPaymentTermsWhat locale, invalidPaymentTermsWhy locale, invalidPaymentTermsFix locale)
    ContractAlreadyTerminated i ->
        ( contractAlreadyTerminatedWhat locale (displayId i)
        , contractAlreadyTerminatedWhy locale
        , contractAlreadyTerminatedFix locale
        )
    ContractEvidenceNotFound i ->
        ( contractEvidenceNotFoundWhat locale (displayId i)
        , contractEvidenceNotFoundWhy locale
        , contractEvidenceNotFoundFix locale
        )
    ContractEvidenceAlreadyLinked _ i ->
        ( contractEvidenceAlreadyLinkedWhat locale (displayId i)
        , contractEvidenceAlreadyLinkedWhy locale
        , contractEvidenceAlreadyLinkedFix locale
        )
    ContractEvidenceNotLinked _ i ->
        ( contractEvidenceNotLinkedWhat locale (displayId i)
        , contractEvidenceNotLinkedWhy locale
        , contractEvidenceNotLinkedFix locale
        )
    TermsAlreadyAgreed i ->
        ( termsAlreadyAgreedWhat locale (displayId i)
        , termsAlreadyAgreedWhy locale
        , termsAlreadyAgreedFix locale
        )
    TermsNotAgreed i -> (termsNotAgreedWhat locale (displayId i), termsNotAgreedWhy locale, termsNotAgreedFix locale)
    PaymentStatedTwice i ->
        ( paymentStatedTwiceWhat locale (displayId i)
        , paymentStatedTwiceWhy locale
        , paymentStatedTwiceFix locale
        )
    ConventionFromAnotherCounterparty i ->
        ( conventionFromAnotherCounterpartyWhat locale (displayId i)
        , conventionFromAnotherCounterpartyWhy locale
        , conventionFromAnotherCounterpartyFix locale
        )
    TermsRejected e -> scheduleText lang e
    SettlementRejected e -> settlementText lang e
    ApportionmentRejected e -> apportionmentText lang e
    CounterpartyScheduleRejected e -> counterpartyScheduleText lang e
    where
        locale = localeOf lang


scheduleText :: Language -> ScheduleError -> (Text, Text, Text)
scheduleText lang = \case
    NegativeRate day -> (negativeRateWhat locale (T.show day), negativeRateWhy locale, negativeRateFix locale)
    RatesNotInOrder -> (ratesNotInOrderWhat locale, ratesNotInOrderWhy locale, ratesNotInOrderFix locale)
    NoRateAtOpening -> (noRateAtOpeningWhat locale, noRateAtOpeningWhy locale, noRateAtOpeningFix locale)
    InvalidCycle n -> (invalidCycleWhat locale n, invalidCycleWhy locale, invalidCycleFix locale)
    InvalidNumberOfDues n -> (invalidNumberOfDuesWhat locale n, invalidNumberOfDuesWhy locale, invalidNumberOfDuesFix locale)
    FirstDueNotAfterOpening ->
        ( firstDueNotAfterOpeningWhat locale
        , firstDueNotAfterOpeningWhy locale
        , firstDueNotAfterOpeningFix locale
        )
    FirstDueNotAtMonthEnd day ->
        ( firstDueNotAtMonthEndWhat locale (T.show day)
        , firstDueNotAtMonthEndWhy locale
        , firstDueNotAtMonthEndFix locale
        )
    LevelPaymentInAdvance ->
        (levelPaymentInAdvanceWhat locale, levelPaymentInAdvanceWhy locale, levelPaymentInAdvanceFix locale)
    AmendmentBeforeOpening day ->
        ( amendmentBeforeOpeningWhat locale (T.show day)
        , amendmentBeforeOpeningWhy locale
        , amendmentBeforeOpeningFix locale
        )
    AmendmentOutOfOrder day ->
        ( amendmentOutOfOrderWhat locale (T.show day)
        , amendmentOutOfOrderWhy locale
        , amendmentOutOfOrderFix locale
        )
    AmendmentRepeated day ->
        ( amendmentRepeatedWhat locale (T.show day)
        , amendmentRepeatedWhy locale
        , amendmentRepeatedFix locale
        )
    NewDueBeforeAmendment day ->
        ( newDueBeforeAmendmentWhat locale (T.show day)
        , newDueBeforeAmendmentWhy locale
        , newDueBeforeAmendmentFix locale
        )
    AdvanceInterestAlreadyPaid day ->
        ( advanceInterestAlreadyPaidWhat locale (T.show day)
        , advanceInterestAlreadyPaidWhy locale
        , advanceInterestAlreadyPaidFix locale
        )
    PrepaymentExceedsPrincipal day amount ->
        ( prepaymentExceedsPrincipalWhat locale (moneyText lang amount) (T.show day)
        , prepaymentExceedsPrincipalWhy locale
        , prepaymentExceedsPrincipalFix locale
        )
    NoPaymentToReduce day ->
        ( noPaymentToReduceWhat locale (T.show day)
        , noPaymentToReduceWhy locale
        , noPaymentToReduceFix locale
        )
    NothingLeftToAmend day ->
        ( nothingLeftToAmendWhat locale (T.show day)
        , nothingLeftToAmendWhy locale
        , nothingLeftToAmendFix locale
        )
    PrincipalNotReduced key ->
        ( principalNotReducedWhat locale (lineText lang key)
        , principalNotReducedWhy locale
        , principalNotReducedFix locale
        )
    where
        locale = localeOf lang


lineText :: Language -> LineKey -> Text
lineText lang = \case
    Installment n -> installmentNumber locale n
    OpeningInterest -> paymentAtStart locale
    PrepaymentLine _ -> prepaymentNumber locale
    where
        locale = localeOf lang


counterpartyScheduleText :: Language -> CounterpartyScheduleError -> (Text, Text, Text)
counterpartyScheduleText lang = \case
    StatedAmountNegative n ->
        (statedAmountNegativeWhat locale n, statedAmountNegativeWhy locale, statedAmountNegativeFix locale)
    StatedOutOfOrder n -> (statedOutOfOrderWhat locale n, statedOutOfOrderWhy locale, statedOutOfOrderFix locale)
    StatedOutsidePlan n -> (statedOutsidePlanWhat locale n, statedOutsidePlanWhy locale, statedOutsidePlanFix locale)
    NoSuchCounterpartySchedule n ->
        ( noSuchCounterpartyScheduleWhat locale n
        , noSuchCounterpartyScheduleWhy locale
        , noSuchCounterpartyScheduleFix locale
        )
    CounterpartyScheduleAlreadyWithdrawn n ->
        ( counterpartyScheduleAlreadyWithdrawnWhat locale n
        , counterpartyScheduleAlreadyWithdrawnWhy locale
        , counterpartyScheduleAlreadyWithdrawnFix locale
        )
    where
        locale = localeOf lang


apportionmentText :: Language -> ApportionmentError -> (Text, Text, Text)
apportionmentText lang = \case
    NotWholeCalendarMonths ->
        ( notWholeCalendarMonthsWhat locale
        , notWholeCalendarMonthsWhy locale
        , notWholeCalendarMonthsFix locale
        )
    NotWholeContractMonths ->
        ( notWholeContractMonthsWhat locale
        , notWholeContractMonthsWhy locale
        , notWholeContractMonthsFix locale
        )
    StartsOnFirstOfMonth ->
        (startsOnFirstOfMonthWhat locale, startsOnFirstOfMonthWhy locale, startsOnFirstOfMonthFix locale)
    NoSuchApportionment n -> (noSuchApportionmentWhat locale n, noSuchApportionmentWhy locale, noSuchApportionmentFix locale)
    ApportionmentNotRunning n ->
        ( apportionmentNotRunningWhat locale n
        , apportionmentNotRunningWhy locale
        , apportionmentNotRunningFix locale
        )
    EndOutsidePeriod day ->
        (endOutsidePeriodWhat locale (T.show day), endOutsidePeriodWhy locale, endOutsidePeriodFix locale)
    InvalidRefund amount ->
        (invalidRefundWhat locale (moneyText lang amount), invalidRefundWhy locale, invalidRefundFix locale)
    where
        locale = localeOf lang


settlementText :: Language -> SettlementError -> (Text, Text, Text)
settlementText lang = \case
    NoSuchPayment key ->
        ( noSuchPaymentWhat locale (payment key)
        , noSuchPaymentWhy locale
        , noSuchPaymentFix locale
        )
    SettlingJournalNotFound i ->
        ( settlingJournalNotFoundWhat locale (displayId i)
        , settlingJournalNotFoundWhy locale
        , settlingJournalNotFoundFix locale
        )
    SettlingJournalCancelled i ->
        ( settlingJournalCancelledWhat locale (displayId i)
        , settlingJournalCancelledWhy locale
        , settlingJournalCancelledFix locale
        )
    AlreadyMatched key i ->
        ( alreadyMatchedWhat locale (displayId i) (payment key)
        , alreadyMatchedWhy locale
        , alreadyMatchedFix locale
        )
    SettlementNotMatched key i ->
        ( settlementNotMatchedWhat locale (displayId i) (payment key)
        , settlementNotMatchedWhy locale
        , settlementNotMatchedFix locale
        )
    SettlingLineNotFound i n ->
        ( settlingLineNotFoundWhat locale (displayId i) n
        , settlingLineNotFoundWhy locale
        , settlingLineNotFoundFix locale
        )
    SettlingLineOnWrongSide i n ->
        ( settlingLineOnWrongSideWhat locale (displayId i) n
        , settlingLineOnWrongSideWhy locale
        , settlingLineOnWrongSideFix locale
        )
    SettlingLineExceeded i n left wanted ->
        ( settlingLineExceededWhat locale (money left) (displayId i) n (money wanted)
        , settlingLineExceededWhy locale
        , settlingLineExceededFix locale
        )
    OrderNotFollowed p q ->
        ( orderNotFollowedWhat locale (purpose p) (purpose q)
        , orderNotFollowedWhy locale
        , orderNotFollowedFix locale
        )
    NoStatutoryOrder day ->
        ( noStatutoryOrderWhat locale (T.show day)
        , noStatutoryOrderWhy locale
        , noStatutoryOrderFix locale
        )
    MoreThanOwed owed received ->
        ( moreThanOwedWhat locale (money owed) (money received)
        , moreThanOwedWhy locale
        , moreThanOwedFix locale
        )
    NothingOwed key ->
        ( nothingOwedWhat locale (payment key)
        , nothingOwedWhy locale
        , nothingOwedFix locale
        )
    CandidateAlreadyMade item i ->
        ( candidateAlreadyMadeWhat locale (displayId i) (planned item)
        , candidateAlreadyMadeWhy locale
        , candidateAlreadyMadeFix locale
        )
    PartsNotObvious i ->
        ( partsNotObviousWhat locale (displayId i)
        , partsNotObviousWhy locale
        , partsNotObviousFix locale
        )
    PaidBeforeOpening day ->
        ( paidBeforeOpeningWhat locale (T.show day)
        , paidBeforeOpeningWhy locale
        , paidBeforeOpeningFix locale
        )
    NoAccountFor p ->
        ( noAccountForWhat locale (purpose p)
        , noAccountForWhy locale
        , noAccountForFix locale
        )
    NoInterestToAccrue day ->
        ( noInterestToAccrueWhat locale (T.show day)
        , noInterestToAccrueWhy locale
        , noInterestToAccrueFix locale
        )
    where
        locale = localeOf lang
        money = moneyText lang . functionalMoney
        payment = lineText lang
        planned = \case
            PlannedPayment key -> payment key
            InterestThrough day -> interestThrough locale (T.show day)
        purpose = \case
            Fees -> purposeFees locale
            Interest -> purposeInterest locale
            Principal -> purposePrincipal locale
