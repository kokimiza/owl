{-# LANGUAGE TemplateHaskell #-}

{- | 文言：拠点・取引先・仕訳辞書の業務規則による拒否（11.5, UX-012, 付録 D の E-MST）。

取引先・拠点・仕訳辞書は短縮 ID で、科目はコードと名前で示す（NFR-SEC-007）。コードは付録 D の表から引く。
文言の正本は @messages/failure/master/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Master
    ( masterExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Book (BookError (..))
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (Money (..))
import Interface.Catalog.Failure (Explanation (..), FailureLabels (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)

import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as Template
import Domain.Master.Office qualified as Office


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/master"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


{- | マスタの規則による拒否の説明。マスタの規則でなければ 'Nothing'。
@name@ は拒否した規則の名前（構成子）で、付録 D のコードを引く。
-}
masterExplanation :: Language -> FailureLabels -> Text -> BookError -> Maybe Explanation
masterExplanation lang labels name = \case
    BookOfficeError e -> explained (officeText lang e)
    BookCounterpartyError e -> explained (counterpartyText lang e)
    BookJournalTemplateError e -> explained (templateText lang labels e)
    _ -> Nothing
    where
        explained (what, why, fix) = (\(code, _) -> Explanation code what why fix) <$> findRuleCode name


officeText :: Language -> Office.OfficeError -> (Text, Text, Text)
officeText lang = \case
    Office.DuplicateOfficeId _ -> (duplicateIdWhat locale, duplicateIdWhy locale, duplicateIdFix locale)
    Office.OfficeNotFound i -> (notFoundWhat locale (displayId i), notFoundWhy locale, notFoundFix locale)
    Office.BlankOfficeName -> (blankNameWhat locale, blankNameWhy locale, blankNameFix locale)
    Office.BlankAddressLine -> (blankItemWhat locale, blankItemWhy locale, blankItemFix locale)
    Office.InvalidOfficeDates -> (officeDatesWhat locale, officeDatesWhy locale, officeDatesFix locale)
    Office.OfficeAlreadyClosed i -> (alreadyInactiveWhat locale (displayId i), alreadyInactiveWhy locale, alreadyInactiveFix locale)
    Office.InvalidPrimaryOffice _ -> (primaryOfficeWhat locale, primaryOfficeWhy locale, primaryOfficeFix locale)
    where
        locale = localeOf lang


counterpartyText :: Language -> Counterparty.CounterpartyError -> (Text, Text, Text)
counterpartyText lang = \case
    Counterparty.DuplicateCounterpartyId _ -> (duplicateIdWhat locale, duplicateIdWhy locale, duplicateIdFix locale)
    Counterparty.CounterpartyNotFound i -> (notFoundWhat locale (displayId i), notFoundWhy locale, notFoundFix locale)
    Counterparty.BlankCounterpartyName -> (blankNameWhat locale, blankNameWhy locale, blankNameFix locale)
    Counterparty.BlankCounterpartyKana -> (blankItemWhat locale, blankItemWhy locale, blankItemFix locale)
    Counterparty.BlankCounterpartyPaymentTerms -> (blankItemWhat locale, blankItemWhy locale, blankItemFix locale)
    Counterparty.DuplicateCounterpartyRole _ -> (duplicateItemWhat locale, duplicateItemWhy locale, duplicateItemFix locale)
    Counterparty.CounterpartyUnchanged i -> (unchangedWhat locale (displayId i), unchangedWhy locale, unchangedFix locale)
    Counterparty.CounterpartyAlreadyInactive i -> (alreadyInactiveWhat locale (displayId i), alreadyInactiveWhy locale, alreadyInactiveFix locale)
    Counterparty.CounterpartyAlreadyActive i -> (alreadyActiveWhat locale (displayId i), alreadyActiveWhy locale, alreadyActiveFix locale)
    where
        locale = localeOf lang


templateText :: Language -> FailureLabels -> Template.JournalTemplateError -> (Text, Text, Text)
templateText lang labels = \case
    Template.DuplicateJournalTemplateId _ -> (duplicateIdWhat locale, duplicateIdWhy locale, duplicateIdFix locale)
    Template.JournalTemplateNotFound i -> (notFoundWhat locale (displayId i), notFoundWhy locale, notFoundFix locale)
    Template.BlankJournalTemplateName -> (blankNameWhat locale, blankNameWhy locale, blankNameFix locale)
    Template.BlankJournalTemplateDescription -> (blankItemWhat locale, blankItemWhy locale, blankItemFix locale)
    Template.BlankSearchTerm -> (blankItemWhat locale, blankItemWhy locale, blankItemFix locale)
    Template.DuplicateSearchTerm _ -> (duplicateItemWhat locale, duplicateItemWhy locale, duplicateItemFix locale)
    Template.NoDebitTemplateLine -> (oneSidedWhat locale, oneSidedWhy locale, oneSidedFix locale)
    Template.NoCreditTemplateLine -> (oneSidedWhat locale, oneSidedWhy locale, oneSidedFix locale)
    Template.UnbalancedTemplate debit credit ->
        (unbalancedWhat locale (amount credit) (amount debit), unbalancedWhy locale, unbalancedFix locale)
    Template.JournalTemplateUnchanged i -> (unchangedWhat locale (displayId i), unchangedWhy locale, unchangedFix locale)
    Template.JournalTemplateAlreadyInactive i -> (alreadyInactiveWhat locale (displayId i), alreadyInactiveWhy locale, alreadyInactiveFix locale)
    Template.JournalTemplateAlreadyActive i -> (alreadyActiveWhat locale (displayId i), alreadyActiveWhy locale, alreadyActiveFix locale)
    Template.UnknownAccountOnTemplateLine n a ->
        ( unknownAccountWhat locale n (accountLabel labels a)
        , unknownAccountWhy locale
        , unknownAccountFix locale
        )
    Template.AggregateAccountOnTemplateLine n a ->
        ( aggregateAccountWhat locale n (accountLabel labels a)
        , aggregateAccountWhy locale
        , aggregateAccountFix locale
        )
    Template.InactiveAccountOnTemplateLine n a ->
        ( inactiveAccountWhat locale n (accountLabel labels a)
        , inactiveAccountWhy locale
        , inactiveAccountFix locale
        )
    Template.SubaccountMismatchOnTemplateLine n _ a ->
        ( subaccountMismatchWhat locale n (accountLabel labels a)
        , subaccountMismatchWhy locale
        , subaccountMismatchFix locale
        )
    Template.InactiveSubaccountOnTemplateLine n s ->
        ( inactiveAccountWhat locale n (subaccountLabel labels s)
        , inactiveAccountWhy locale
        , inactiveAccountFix locale
        )
    Template.RequiredSubaccountMissingOnTemplateLine n a ->
        ( subaccountMissingWhat locale n (accountLabel labels a)
        , subaccountMissingWhy locale
        , subaccountMissingFix locale
        )
    Template.CounterpartyUnavailableOnTemplateLine n c _ ->
        ( counterpartyUnavailableWhat locale n (displayId c)
        , counterpartyUnavailableWhy locale
        , counterpartyUnavailableFix locale
        )
    Template.JournalTemplateInactive i ->
        (templateInactiveWhat locale (displayId i), templateInactiveWhy locale, templateInactiveFix locale)
    Template.MissingAmountOnTemplateLine n -> (missingAmountWhat locale n, missingAmountWhy locale, missingAmountFix locale n)
    Template.UnknownAmountLine n -> (unknownAmountLineWhat locale n, unknownAmountLineWhy locale, unknownAmountLineFix locale)
    Template.DuplicateAmountLine n -> (duplicateAmountLineWhat locale n, duplicateAmountLineWhy locale, duplicateAmountLineFix locale)
    where
        locale = localeOf lang
        amount = T.show . minor
