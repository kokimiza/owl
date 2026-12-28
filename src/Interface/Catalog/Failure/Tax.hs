{-# LANGUAGE TemplateHaskell #-}

{- | 文言：税務判定の内容と、規則の前提への回答の拒否（11.5、6.16・6.19）。
文言の正本は @messages/failure/tax/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Tax
    ( taxExplanation
    , unknownConditionExplanation
    , returnExplanation
    , filedPeriodExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.LegalRule (Condition (..))
import Domain.Tax (TaxCategory (..), TaxError (..))
import Domain.TaxReturn (TaxReturnError (..), TaxReturnId, TaxReturnInput (..))
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Failure (Explanation (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)
import Interface.Catalog.Tax.Return (filedTaxText)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/tax"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | @name@ は拒否した規則の名前（構成子）で、付録 D のコードを引く。固有の文言がなければ 'Nothing'。
taxExplanation :: Language -> Text -> TaxError -> Maybe Explanation
taxExplanation lang name = \case
    UnknownCondition (Condition c) known ->
        explained
            name
            ( unknownConditionWhat locale c
            , unknownConditionWhy locale
            , unknownConditionFix locale case known of
                [] -> noConditions locale
                _ -> T.intercalate listSeparator [k | Condition k <- known]
            )
    ContradictsCategory Taxable ->
        explained name (taxableAtZeroWhat locale, taxableAtZeroWhy locale, taxableAtZeroFix locale)
    ContradictsCategory _ ->
        explained name (taxOnUntaxedWhat locale, taxOnUntaxedWhy locale, taxOnUntaxedFix locale)
    _ -> Nothing
    where
        locale = localeOf lang


-- | 採用した規則のどれにもない前提への回答。
unknownConditionExplanation :: Language -> Text -> Condition -> Maybe Explanation
unknownConditionExplanation lang name (Condition c) =
    explained name (unknownAnywhereWhat locale c, unknownAnywhereWhy locale, unknownAnywhereFix locale)
    where
        locale = localeOf lang


-- | 申告の記録の拒否。@shown@ は申告の識別子の表示。
returnExplanation
    :: Language -> (TaxReturnId -> Text) -> Text -> TaxReturnError -> Maybe Explanation
returnExplanation lang shown name = \case
    InitialReturnExists i ->
        explained
            name
            ( initialReturnExistsWhat locale (shown i)
            , initialReturnExistsWhy locale
            , initialReturnExistsFix locale (shown i)
            )
    ReturnPeriodNotRecorded period ->
        explained
            name
            ( periodNotRecordedWhat locale (taxPeriodText period)
            , periodNotRecordedWhy locale
            , periodNotRecordedFix locale
            )
    ReturnAlreadyWithdrawn i ->
        explained
            name
            (returnWithdrawnWhat locale (shown i), returnWithdrawnWhy locale, returnWithdrawnFix locale)
    ReturnHasAmendment i ->
        explained
            name
            (returnAmendedWhat locale (shown i), returnAmendedWhy locale, returnAmendedFix locale (shown i))
    _ -> Nothing
    where
        locale = localeOf lang


-- | 申告済みの期間の締めの再開。@returns@ は、その期間の申告。
filedPeriodExplanation :: Language -> Text -> [TaxReturnInput] -> Maybe Explanation
filedPeriodExplanation lang name returns =
    explained
        name
        ( filedPeriodWhat locale (T.intercalate listSeparator (map described returns))
        , filedPeriodWhy locale
        , filedPeriodFix locale
        )
    where
        locale = localeOf lang
        described r =
            T.unwords
                [filedTaxText lang (returnTax r), taxPeriodText (returnPeriod r), T.show (returnFiledOn r)]


explained :: Text -> (Text, Text, Text) -> Maybe Explanation
explained name (what, why, fix) = (\(code, _) -> Explanation code what why fix) <$> findRuleCode name


listSeparator :: Text
listSeparator = ", "
