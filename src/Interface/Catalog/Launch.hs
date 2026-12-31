{-# LANGUAGE TemplateHaskell #-}

{- | 文言：起動の引数の誤り（UX-019）。オプションの名前は言語によらない。
文言の正本は @messages/launch/@ の JSON 定義。
-}
module Interface.Catalog.Launch
    ( launchErrorText
    , usageText
    , helpHintText
    , deviceUnusableText
    )
where

import Data.Char (isAsciiUpper)
import Data.Foldable (toList)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)
import Interface.Cli (LaunchError (..), Misuse (..))
import Interface.Cli.Usage (commandForms, usageTerms)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/launch"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


launchErrorText :: Language -> LaunchError -> Text
launchErrorText lang = \case
    UnknownCommand command -> errorUnknownCommand locale (T.pack command)
    UnknownOption option -> errorUnknownOption locale (T.pack option)
    UnusedOption option -> errorUnusedOption locale (T.pack option)
    DuplicateOption option -> errorDuplicateOption locale (T.pack option)
    MissingValue option -> errorMissingValue locale (T.pack option)
    ExtraArgument arg -> errorExtraArgument locale (T.pack arg)
    ConflictingOptions -> errorConflictingOptions locale
    BadAddress addr -> errorBadAddress locale addr
    CommandUsage command -> formsText lang (commandForms command)
    Misused misuse forms -> misuseText <> formsText lang forms
        where
            misuseText = case misuse of
                HelpAsked -> mempty
                NotUsedHere option -> errorNotUsedHere locale option <> "\n"
                NeedsValue option -> errorNeedsValue locale option <> "\n"
                NeedsOptions options -> errorNeedsOptions locale (T.unwords (toList options)) <> "\n"
                RefusesValue option value -> errorRefusesValue locale option value <> "\n"
                NoSuchForm -> errorNoSuchForm locale <> "\n"
    where
        locale = localeOf lang


-- | 書き方と、その中で名前だけを示した部分の中身。
formsText :: Language -> [Text] -> Text
formsText lang forms = T.intercalate "\n  " (formsHeading locale : map (displayForm lang) forms <> map term mentioned)
    where
        locale = localeOf lang
        term (name, definition) = termLine locale definition name
        mentioned = [t | t@(name, _) <- usageTerms, name `elem` closure (concatMap wordsOf forms)]
        -- 中身がさらに名前を含むことがある（DECISION の中の OUTLINE など）
        closure names =
            names
                <> [w | (name, definition) <- usageTerms, name `elem` names, w <- closure (wordsOf definition)]
        wordsOf = T.split (\c -> not (isAsciiUpper c || c == '-'))


usageText :: Language -> Text
usageText lang = usageHeading locale <> commands
    where
        locale = localeOf lang
        commands =
            T.concat
                ["\n       " <> displayForm lang form | c <- [minBound .. maxBound], form <- commandForms c]


-- | 24.2。引数の診断に使う書式はそのままに、表示時に機能の範囲を添える。
displayForm :: Language -> Text -> Text
displayForm lang form
    | experimental = form <> "  [" <> experimentalLabel (localeOf lang) <> "]"
    | otherwise = form
    where
        experimental = case T.words form of
            "owl" : command : args ->
                command
                    `elem` [ "explore"
                           , "sandbox"
                           , "contract"
                           , "schedule"
                           , "deadlines"
                           , "dim"
                           , "dept"
                           , "recurring"
                           , "reversal"
                           , "forecast"
                           , "actor"
                           , "signin"
                           , "signout"
                           , "whoami"
                           ]
                    || case (command, args) of
                        ("master", _) -> "template" `T.isInfixOf` form
                        ("report", action : _) -> action `elem` ["restate", "retro", "reclassify"]
                        ("export", action : _) -> action `elem` ["hledger", "beancount", "advisor"]
                        ("storage", "add" : kind : _) -> kind `elem` ["nas", "s3"]
                        ("tax", "return" : _) -> "--amends" `elem` args
                        ("book", "currency" : _) -> True
                        _ -> False
            _ -> False


-- | 使い方の見方の案内。
helpHintText :: Language -> Text
helpHintText = helpHint . localeOf


-- | この端末の Peer ID のファイルを読めない・作れない（9.9）。作り直すと他の端末から別の端末に見えるので、黙って作り直さない。
deviceUnusableText :: Language -> FilePath -> Text
deviceUnusableText lang path = deviceUnusable (localeOf lang) (T.pack path)
