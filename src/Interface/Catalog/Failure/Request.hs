{-# LANGUAGE TemplateHaskell #-}

{- | 文言：入力をドメインの値に詰め替えられない（11.5, UX-012）。ドメインには届いていない。

利用者が打った語（科目のコード・短縮 ID）はそのまま示す。取引先名は示さず、候補の短縮 ID だけを示す（NFR-SEC-007）。
文言の正本は @messages/failure/request/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Request
    ( requestExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Application.Port.Resolve.Error (RequestError (..))
import Interface.Catalog.Failure (Explanation (..), listSeparator)
import Interface.Catalog.Failure.Rule (codeOfRule)
import Interface.Catalog.Language (Language, localeOf)
import Query.Export.Value (percentText)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/request"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


requestExplanation :: Language -> RequestError -> Explanation
requestExplanation lang e = Explanation (codeOfRule e) what why fix
    where
        (what, why, fix) = textOf lang e


textOf :: Language -> RequestError -> (Text, Text, Text)
textOf lang = \case
    UnknownAccountCode c ->
        ( unknownAccountCodeWhat locale c
        , unknownAccountCodeWhy locale
        , unknownAccountCodeFix locale
        )
    UnknownSubaccountCode a s ->
        ( unknownSubaccountCodeWhat locale a s
        , unknownSubaccountCodeWhy locale
        , unknownSubaccountCodeFix locale
        )
    UnknownReference r ->
        ( unknownReferenceWhat locale r
        , unknownReferenceWhy locale
        , unknownReferenceFix locale
        )
    AmbiguousReference r cs ->
        ( ambiguousReferenceWhat locale (T.intercalate listSeparator cs) r
        , ambiguousReferenceWhy locale
        , ambiguousReferenceFix locale
        )
    WrongReferenceKind r ->
        ( wrongReferenceKindWhat locale r
        , wrongReferenceKindWhy locale
        , wrongReferenceKindFix locale
        )
    MalformedReference r ->
        ( malformedReferenceWhat locale r
        , malformedReferenceWhy locale
        , malformedReferenceFix locale
        )
    TooShortReference r ->
        ( tooShortReferenceWhat locale r
        , tooShortReferenceWhy locale
        , tooShortReferenceFix locale
        )
    EmptyReason field ->
        ( emptyReasonWhat locale field
        , emptyReasonWhy locale
        , emptyReasonFix locale
        )
    NonPositiveAmount n ->
        ( nonPositiveAmountWhat locale n
        , nonPositiveAmountWhy locale
        , nonPositiveAmountFix locale
        )
    UnsupportedCurrencyCode c ->
        ( unsupportedCurrencyCodeWhat locale c
        , unsupportedCurrencyCodeWhy locale
        , unsupportedCurrencyCodeFix locale
        )
    InvalidContentHash _ ->
        ( invalidContentHashWhat locale
        , invalidContentHashWhy locale
        , invalidContentHashFix locale
        )
    DayWithoutFiscalYear day ->
        ( dayWithoutFiscalYearWhat locale (T.show day)
        , dayWithoutFiscalYearWhy locale
        , dayWithoutFiscalYearFix locale
        )
    InvalidDateRange from to ->
        ( invalidDateRangeWhat locale (T.show from) (T.show to)
        , invalidDateRangeWhy locale
        , invalidDateRangeFix locale
        )
    InvalidRegistrationNumber _ ->
        ( invalidRegistrationNumberWhat locale
        , invalidRegistrationNumberWhy locale
        , invalidRegistrationNumberFix locale
        )
    AmbiguousCounterpartyName _ cs ->
        ( ambiguousCounterpartyNameWhat locale (T.intercalate listSeparator cs)
        , ambiguousCounterpartyNameWhy locale
        , ambiguousCounterpartyNameFix locale
        )
    UnknownDepartment name ->
        ( unknownDepartmentWhat locale name
        , unknownDepartmentWhy locale
        , unknownDepartmentFix locale
        )
    AmbiguousDepartment name cs ->
        ( ambiguousDepartmentWhat locale name (T.intercalate listSeparator cs)
        , ambiguousDepartmentWhy locale
        , ambiguousDepartmentFix locale
        )
    RepeatedAxis value -> (repeatedAxisWhat locale value, repeatedAxisWhy locale, repeatedAxisFix locale)
    InvalidTaxAmount amount ->
        ( invalidTaxAmountWhat locale amount
        , invalidTaxAmountWhy locale
        , invalidTaxAmountFix locale
        )
    TaxRateOnUntaxed rate ->
        ( taxRateOnUntaxedWhat locale (percentText rate)
        , taxRateOnUntaxedWhy locale
        , taxRateOnUntaxedFix locale
        )
    RegistrationCheckedInFuture day ->
        ( checkedInFutureWhat locale (T.show day)
        , checkedInFutureWhy locale
        , checkedInFutureFix locale
        )
    TaxRateNotInRules rate known ->
        ( taxRateNotInRulesWhat
            locale
            (T.intercalate listSeparator (map percentText known))
            (percentText rate)
        , taxRateNotInRulesWhy locale
        , taxRateNotInRulesFix locale
        )
    InvalidClearingLine line ->
        ( invalidClearingLineWhat locale line
        , invalidClearingLineWhy locale
        , invalidClearingLineFix locale
        )
    ClearingRequiresPosted ->
        ( clearingRequiresPostedWhat locale
        , clearingRequiresPostedWhy locale
        , clearingRequiresPostedFix locale
        )
    DuplicateAnswer name -> (duplicateAnswerWhat locale name, duplicateAnswerWhy locale, duplicateAnswerFix locale)
    where
        locale = localeOf lang
