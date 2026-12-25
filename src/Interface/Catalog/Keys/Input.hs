{-# LANGUAGE TemplateHaskell #-}

-- | 文言：入力と操作（入力欄・選択・設定・書き出し・管理会計）のキー（正本は @messages/keys/input/@）。
module Interface.Catalog.Keys.Input
    ( managementKeys
    , wizardKeys
    , confirmApproveText
    , confirmTitleText
    , settingsKeys
    , formKeys
    , recoveryFormKeys
    , shownRecoveryKeys
    , lookupKeys
    )
where

import Brick.Keybindings (bind, ctrl)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys.Common
import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Book.Recovery (ShownRecoveryKey (..))
import Interface.Controller.Export.Wizard (WizardKey (..))
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Keys (ScreenKeys (..))
import Interface.Controller.Management.Budget (ManagementKey (..))
import Interface.Controller.Master.Lookup (LookupKey (..))
import Interface.Controller.Preferences.Settings (SettingsKey (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/keys/input"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


{- | 管理会計画面（予算予実・費用配賦・資金繰り予測）のキー。
対象期間・科目・部門は小文字で次、大文字で前に巡回する。
-}
managementKeys :: Language -> ScreenKeys ManagementKey
managementKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            ManagementNextTab -> [bind Vty.KRight, bind '\t']
            ManagementPreviousTab -> [bind Vty.KLeft, bind Vty.KBackTab]
            ManagementPrevious -> [bind Vty.KUp, bind 'k']
            ManagementNext -> [bind Vty.KDown, bind 'j']
            ManagementPagePrevious -> [bind Vty.KPageUp]
            ManagementPageNext -> [bind Vty.KPageDown]
            ManagementPeriodNext -> [bind 'p']
            ManagementPeriodPrevious -> [bind 'P']
            ManagementAccountNext -> [bind 'a']
            ManagementAccountPrevious -> [bind 'A']
            ManagementDepartmentNext -> [bind 'b']
            ManagementDepartmentPrevious -> [bind 'B']
            ManagementEditionNext -> [bind 'v']
            ManagementBudgetNext -> [bind 'V']
            ManagementMakeDraft -> [bind 'd']
            ManagementOpenMaster -> [masterKey]
            ManagementHelp -> [bind '?']
            ManagementClose -> [bind Vty.KEsc]
            ManagementQuit -> [bind 'q']
        say = \case
            ManagementNextTab -> managementNextTab locale
            ManagementPreviousTab -> managementPreviousTab locale
            ManagementPrevious -> managementPrevious locale
            ManagementNext -> managementNext locale
            ManagementPagePrevious -> managementPagePrevious locale
            ManagementPageNext -> managementPageNext locale
            ManagementPeriodNext -> managementPeriodNext locale
            ManagementPeriodPrevious -> managementPeriodPrevious locale
            ManagementAccountNext -> managementAccountNext locale
            ManagementAccountPrevious -> managementAccountPrevious locale
            ManagementDepartmentNext -> managementDepartmentNext locale
            ManagementDepartmentPrevious -> managementDepartmentPrevious locale
            ManagementEditionNext -> managementEditionNext locale
            ManagementBudgetNext -> managementBudgetNext locale
            ManagementMakeDraft -> managementDraftOccurrence locale
            ManagementOpenMaster -> managementMasterData locale
            ManagementHelp -> managementHelp locale
            ManagementClose -> managementBack locale
            ManagementQuit -> managementQuit locale


-- | 出力ウィザードのキー。保存場所の行では文字入力も受け付ける（Tui 側）。
wizardKeys :: Language -> ScreenKeys WizardKey
wizardKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            WizardPrevious -> [bind Vty.KUp]
            WizardNext -> [bind Vty.KDown]
            WizardValuePrevious -> [bind Vty.KLeft]
            WizardValueNext -> [bind Vty.KRight]
            WizardConfirm -> [bind Vty.KEnter]
            WizardOpenMaster -> [masterKey]
            WizardHelp -> [bind '?']
            WizardClose -> [bind Vty.KEsc]
            WizardQuit -> [bind 'q']
        say = \case
            WizardPrevious -> wizardPrevious locale
            WizardNext -> wizardNext locale
            WizardValuePrevious -> wizardValuePrevious locale
            WizardValueNext -> wizardValueNext locale
            WizardConfirm -> wizardConfirm locale
            WizardOpenMaster -> wizardMasterData locale
            WizardHelp -> wizardHelp locale
            WizardClose -> wizardClose locale
            WizardQuit -> wizardQuit locale


confirmApproveText, confirmTitleText :: Language -> Text
confirmApproveText lang = confirmApprove (localeOf lang)
confirmTitleText lang = confirmTitle (localeOf lang)


settingsKeys :: Language -> ScreenKeys SettingsKey
settingsKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            SettingsPrevious -> [bind Vty.KUp, bind 'k']
            SettingsNext -> [bind Vty.KDown, bind 'j']
            ValuePrevious -> [bind Vty.KLeft]
            ValueNext -> [bind Vty.KRight]
            SaveSettings -> [bind Vty.KEnter]
            CancelSettings -> [bind Vty.KEsc]
            SettingsHelp -> [bind '?']
            OpenMasterFromSettings -> [masterKey]
        say = \case
            SettingsPrevious -> settingsPrevious locale
            SettingsNext -> settingsNext locale
            ValuePrevious -> settingsPreviousValue locale
            ValueNext -> settingsNextValue locale
            SaveSettings -> settingsSave locale
            CancelSettings -> settingsCancel locale
            SettingsHelp -> settingsHelp locale
            OpenMasterFromSettings -> settingsMasterDataDiscardChanges locale


{- | 入力欄の画面のキー。@withLookup@ は選んだ欄がマスタの項目（科目・取引先・拠点）を受けるか。
そのときだけ、候補を選ぶ @↓@ とマスタを開く @Ctrl+Space@ を受け付ける（FR-MST-007）。
-}
formKeys :: Language -> Bool -> ScreenKeys FormKey
formKeys lang withLookup = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            -- Enter は IME の変換確定と衝突しないよう次の欄へ。送信は Ctrl+S
            NextField -> [bind '\t', bind Vty.KEnter]
            PreviousField -> [bind Vty.KBackTab]
            SubmitForm -> [ctrl 's']
            CancelForm -> [bind Vty.KEsc]
            ChooseSuggestion -> [bind Vty.KDown | withLookup]
            -- 端末によって Ctrl+Space は Ctrl+@ として届く
            BrowseMaster -> concat [[ctrl ' ', ctrl '@'] | withLookup]
        say = \case
            NextField -> formNextField locale
            PreviousField -> formPreviousField locale
            SubmitForm -> formSubmit locale
            CancelForm -> formCancel locale
            ChooseSuggestion -> formChooseSuggestion locale
            BrowseMaster -> formOpenMaster locale


-- | 復旧コードの語を尋ねる画面のキー。@Esc@ は取消ではなく、語をもう一度見る（9.8.5）。
recoveryFormKeys :: Language -> ScreenKeys FormKey
recoveryFormKeys lang =
    common {
        describeKey = \case
            CancelForm -> recoverySeeAgain (localeOf lang)
            key -> describeKey common key
        }
    where
        common = formKeys lang False


-- | 復旧コードの 24 語を示す画面のキー（9.8.5）。
shownRecoveryKeys :: Language -> ScreenKeys ShownRecoveryKey
shownRecoveryKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            HideRecovery -> [bind Vty.KEnter]
            LeaveRecovery -> [bind Vty.KEsc]
        say = \case
            HideRecovery -> recoveryHide locale
            LeaveRecovery -> recoveryLeave locale


-- | 候補・マスタの一覧から選ぶ（FR-MST-007）。
lookupKeys :: Language -> ScreenKeys LookupKey
lookupKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            PickPrevious -> [bind Vty.KUp, bind 'k']
            PickNext -> [bind Vty.KDown, bind 'j']
            PickAccept -> [bind Vty.KEnter]
            PickAcceptNext -> [bind '\t']
            PickAcceptPrevious -> [bind Vty.KBackTab]
            PickClose -> [bind Vty.KEsc]
        say = \case
            PickPrevious -> lookupPrevious locale
            PickNext -> lookupNext locale
            PickAccept -> lookupFillIn locale
            PickAcceptNext -> lookupFillInNextField locale
            PickAcceptPrevious -> lookupFillInPreviousField locale
            PickClose -> lookupClose locale
