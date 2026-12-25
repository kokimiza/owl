{-# LANGUAGE TemplateHaskell #-}

-- | 文言：ヘルプ画面（正本は @messages/keys/help/@）。
module Interface.Catalog.Keys.Help
    ( helpCloseKeysText
    , helpCloseText
    , helpTitleText
    , helpSections
    , isHelpCloseKey
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys.Browse
import Interface.Catalog.Keys.Common
import Interface.Catalog.Keys.Input
import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Keys (HelpScreen (..), ScreenKeys (..), keyHints)
import Interface.Controller.Master.MasterList (MasterTab (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/keys/help"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | ヘルプ画面の題と閉じ方。
helpTitleText, helpCloseText, helpCloseKeysText :: Language -> Text
helpTitleText lang = helpTitle (localeOf lang)
helpCloseText lang = helpClose (localeOf lang)
helpCloseKeysText lang = helpCloseKeys (localeOf lang)


{- | ヘルプ画面の中身：画面ごとに、受理キーから生成した案内（キーと説明）。
案内と受理キーがずれないよう、'keyHints' と同じ出所から作る。
-}

-- | 現在の画面の案内を先頭に出す。
helpSections :: Language -> HelpScreen -> [(Text, [(Text, Text)])]
helpSections lang current =
    [(title, hints) | (screen, title, hints) <- sections, screen == current]
        <> [(title, hints) | (screen, title, hints) <- sections, screen /= current]
    where
        locale = localeOf lang
        sections =
            [ (JournalHelpScreen, helpJournal locale, entries (journalKeys lang))
            , (FinanceHelpScreen, helpFinance locale, entries (financeKeys lang))
            , (MasterHelpScreen, helpMaster locale, entries (masterKeys lang AccountsTab))
            , (SettingsHelpScreen, helpSettings locale, entries (settingsKeys lang))
            , (FormHelpScreen, helpForm locale, entries (formKeys lang True))
            , (LookupHelpScreen, helpLookup locale, entries (lookupKeys lang))
            , (ExploreHelpScreen, helpExplore locale, entries (exploreKeys lang))
            , (ManagementHelpScreen, helpManagement locale, entries (managementKeys lang))
            , (ExportHelpScreen, helpExport locale, entries (wizardKeys lang))
            , (ExplainHelpScreen, helpExplain locale, entries (explainKeys lang))
            , (ScheduleHelpScreen, helpSchedule locale, entries (timelineKeys lang))
            ]
        entries :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> [(Text, Text)]
        entries keys =
            [ (T.intercalate "/" (nubOrd (map keyName bs)), description)
            | (bs, description) <- keyHints keys
            ]


-- | ヘルプを閉じるキー（Esc・?・q）。元の画面に戻るだけで、終了はしない。
isHelpCloseKey :: Vty.Key -> Bool
isHelpCloseKey key = key `elem` [Vty.KEsc, Vty.KChar '?', Vty.KChar 'q']
