{-# LANGUAGE TemplateHaskell #-}

{- | 文言：期限（@owl deadlines@）。
文言の正本は @messages/cli/deadline/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Deadline
    ( adoptFailedText
    , adoptedText
    , completedText
    , noBookText
    , reopenedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.LegalRule (RuleError (..), ruleIdText, ruleVersionNumber)
import Infrastructure.OpenBook (RuleDataError (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/deadline"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


adoptFailedText :: Language -> RuleDataError -> Text
adoptFailedText lang problem = adoptFailed locale case problem of
    RuleDataUnreadable path reason -> rulesUnreadable locale (T.pack path) reason
    RuleFileInvalid path reasons -> rulesInvalid locale (T.pack path) (T.unwords (map T.pack reasons))
    RuleFileNameMismatch path i v -> rulesNameMismatch locale (T.pack path) (ruleOf i v)
    RuleSetInvalid problems -> T.unwords (map violation problems)
    where
        locale = localeOf lang
        ruleOf i v = ruleIdText i <> "@" <> T.show (ruleVersionNumber v)
        violation = \case
            EmptySourceField i v _ -> rulesNoSource locale (ruleOf i v)
            NotPrimarySource i v _ -> rulesNotPrimary locale (ruleOf i v)
            MissingVerification i v -> rulesNotVerified locale (ruleOf i v)
            InvalidEffectivePeriod i v -> rulesBadPeriod locale (ruleOf i v)
            InvalidRuleValue i v -> rulesBadValue locale (ruleOf i v)
            DuplicateRuleVersion i v -> rulesDuplicate locale (ruleOf i v)
            EmptyRuleSetVersion -> rulesNoVersion locale


adoptedText :: Language -> Text -> Int -> Text
adoptedText lang version count = adopted (localeOf lang) count version


completedText :: Language -> Text -> Text
completedText lang p0 = completed (localeOf lang) p0


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


reopenedText :: Language -> Text -> Text
reopenedText lang p0 = reopened (localeOf lang) p0
