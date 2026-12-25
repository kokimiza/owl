{-# LANGUAGE TemplateHaskell #-}

{- | 文言：税務判定の内容と、規則の前提への回答の拒否（11.5、6.16・6.19）。
文言の正本は @messages/failure/tax/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Tax
    ( taxExplanation
    , unknownConditionExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.LegalRule (Condition (..))
import Domain.Tax (TaxCategory (..), TaxError (..))
import Interface.Catalog.Failure (Explanation (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)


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


explained :: Text -> (Text, Text, Text) -> Maybe Explanation
explained name (what, why, fix) = (\(code, _) -> Explanation code what why fix) <$> findRuleCode name


listSeparator :: Text
listSeparator = ", "
