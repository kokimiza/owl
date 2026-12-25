{-# LANGUAGE TemplateHaskell #-}

{- | 文言：契約と返済の条件の規則による拒否（11.5, UX-012, 付録 D の E-CTR・E-SCH）。
文言の正本は @messages/failure/contract/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Contract (contractExplanation) where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Contract (ContractError (..))
import Domain.Contract.Schedule (LineKey (..), ScheduleError (..))
import Domain.Shared.Id (displayId)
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
    :: Language -> (ContractError -> Text) -> (ScheduleError -> Text) -> ContractError -> Maybe Explanation
contractExplanation lang nameOf scheduleNameOf problem =
    (\(code, _) -> Explanation code what why fix) <$> findRuleCode name
    where
        (what, why, fix) = contractText lang problem
        name = case problem of
            TermsRejected e -> scheduleNameOf e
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
        ( principalNotReducedWhat locale (lineText key)
        , principalNotReducedWhy locale
        , principalNotReducedFix locale
        )
    where
        locale = localeOf lang
        lineText = \case
            Installment n -> installmentNumber locale n
            OpeningInterest -> paymentAtStart locale
            PrepaymentLine _ -> prepaymentNumber locale
