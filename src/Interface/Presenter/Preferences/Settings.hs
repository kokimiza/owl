-- | プレゼンター：設定の画面と、設定の保存・読み込みの知らせ（設計書 11.7.2）。
module Interface.Presenter.Preferences.Settings
    ( SettingsScreen (..)
    , SettingLine (..)
    , presentSettings
    , presentSaved
    , presentPreferencesError
    )
where

import Data.Text (Text)

import Interface.Catalog.Keys (hintParts, settingsKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Preferences.Settings (SettingsText (..), settingsText)
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Preferences.Settings (SettingsRow (..))
import Interface.Preferences (Preferences (..), PreferencesError (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))


data SettingLine = SettingLine {
    lineLabel :: Text
    , lineValue :: Text
    , lineSelected :: Bool
    }
    deriving stock (Eq, Show)


data SettingsScreen = SettingsScreen {
    settingsTitle :: Text
    , settingsLines :: [SettingLine]
    , settingsHelp :: [Text]
    }
    deriving stock (Eq, Show)


-- | 編集中の設定。@actors@ はこの帳簿の利用者（Actor ID と表示名）。文言は編集中の言語で示す（選んだ言語をその場で確かめられる）。
presentSettings :: [(Text, Text)] -> SettingsRow -> Preferences -> SettingsScreen
presentSettings actors selected p =
    SettingsScreen
        (say SettingsTitle)
        [ SettingLine (say (label row)) (say (value row)) (row == selected)
        | row <- [minBound .. maxBound]
        ]
        (hintParts (keyHints (settingsKeys (prefLanguage p))))
    where
        say = settingsText (prefLanguage p)
        label = \case
            LanguageRow -> LanguageLabel
            ThemeRow -> ThemeLabel
            PulseRow -> PulseLabel
            ActorRow -> ActorLabel
            SignInRow -> SignInLabel
            SessionRow -> SessionLabel
            SignOutRow -> SignOutLabel
        value = \case
            LanguageRow -> LanguageName (prefLanguage p)
            ThemeRow -> ThemeName (prefTheme p)
            PulseRow -> Seconds (prefPulseSeconds p)
            ActorRow -> case prefDefaultActor p of
                Nothing -> ActorNone
                Just actor -> maybe (ActorElsewhere actor) ActorChosen (lookup actor actors)
            SignInRow -> Switch (prefSignInAtStart p)
            SessionRow -> Hours (prefSessionHours p)
            SignOutRow -> Switch (prefSignOutAtExit p)


presentSaved :: Language -> Notice
presentSaved lang = Notice Succeeded [settingsText lang SettingsSaved]


-- | 読めない・保存できない設定。黙って既定値にしない（NFR-REL-005）。
presentPreferencesError :: Language -> PreferencesError -> Notice
presentPreferencesError lang =
    Notice Failed . pure . settingsText lang . \case
        PreferencesUnreadable path -> SettingsUnreadable path
        PreferencesNotSaved path -> SettingsNotSaved path
