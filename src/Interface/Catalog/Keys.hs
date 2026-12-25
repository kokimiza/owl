{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面ごとの既定のキーと操作の説明（設計書 11.7）。下部の案内の書式も持つ。
文言の正本は @messages/keys/@ の JSON 定義。

マスタ画面を開く @m@ は、文字を入力する画面（入力欄）を除くすべての画面で受け付ける。
-}
module Interface.Catalog.Keys
    ( journalKeys
    , financeKeys
    , managementKeys
    , wizardKeys
    , filterLabelText
    , confirmApproveText
    , confirmTitleText
    , settingsKeys
    , masterKeys
    , formKeys
    , lookupKeys
    , exploreKeys
    , explainKeys
    , timelineKeys
    , hintParts
    , helpTitleText
    , helpCloseText
    , helpCloseKeysText
    , isHelpCloseKey
    , isSubmitKey
    , helpSections
    )
where

import Brick.Keybindings (Binding, bind, ctrl, ppBinding)
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.Timeline (TimelineKey (..))
import Interface.Controller.Export.Wizard (WizardKey (..))
import Interface.Controller.Finance.FinanceList (FinanceKey (..))
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Keys (HelpScreen (..), ScreenKeys (..), keyHints)
import Interface.Controller.Management.Budget (ManagementKey (..))
import Interface.Controller.Master.Lookup (LookupKey (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Preferences.Settings (SettingsKey (..))
import Interface.Controller.Search.Explore (ExploreKey (..))
import Interface.Controller.Traceability.Browse (ExplainKey (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/keys"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


masterKey :: Binding
masterKey = bind 'm'


journalKeys :: Language -> ScreenKeys JournalKey
journalKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            JournalPrevious -> [bind Vty.KUp, bind 'k']
            JournalNext -> [bind Vty.KDown, bind 'j']
            NewTransaction -> [bind 'n']
            ReverseSelected -> [bind 'r']
            ExplainSelected -> [explainKey]
            OpenMasterFromJournal -> [masterKey]
            OpenSettings -> [bind 's']
            OpenExplore -> [bind '/']
            OpenFinance -> [bind 'd']
            OpenManagement -> [bind 'g']
            OpenExport -> [bind 'e']
            FilterJournal -> [bind 'f']
            JournalPagePrevious -> [bind Vty.KPageUp]
            JournalPageNext -> [bind Vty.KPageDown]
            ApproveSelected -> [bind 'a']
            StartSignIn -> [bind 'i']
            StartSignOut -> [bind 'o']
            JournalHelp -> [bind '?']
            Quit -> [bind 'q', bind Vty.KEsc]
        say = \case
            JournalPrevious -> journalPrevious locale
            JournalNext -> journalNext locale
            NewTransaction -> journalNewTransaction locale
            ReverseSelected -> journalReverseSelected locale
            ExplainSelected -> journalExplain locale
            OpenMasterFromJournal -> journalMasterData locale
            OpenSettings -> journalSettings locale
            OpenExplore -> journalExplore locale
            OpenFinance -> journalFinance locale
            OpenManagement -> journalManagement locale
            OpenExport -> journalExport locale
            FilterJournal -> journalFilter locale
            JournalPagePrevious -> journalPagePrevious locale
            JournalPageNext -> journalPageNext locale
            ApproveSelected -> journalApprove locale
            StartSignIn -> journalSignIn locale
            StartSignOut -> journalSignOut locale
            JournalHelp -> journalHelp locale
            Quit -> journalQuit locale


financeKeys :: Language -> ScreenKeys FinanceKey
financeKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            FinanceNextTab -> [bind Vty.KRight, bind '\t']
            FinancePreviousTab -> [bind Vty.KLeft, bind Vty.KBackTab]
            FinancePrevious -> [bind Vty.KUp, bind 'k']
            FinanceNext -> [bind Vty.KDown, bind 'j']
            FinancePagePrevious -> [bind Vty.KPageUp]
            FinancePageNext -> [bind Vty.KPageDown]
            FinanceFilter -> [bind 'f']
            FinanceApprove -> [bind 'a']
            FinanceExplain -> [explainKey]
            FinanceOpenMaster -> [masterKey]
            FinanceOpenManagement -> [bind Vty.KEnter, bind 'g']
            FinanceOpenExport -> [bind 'e']
            FinanceHelp -> [bind '?']
            FinanceClose -> [bind Vty.KEsc]
            FinanceQuit -> [bind 'q']
        say = \case
            FinanceNextTab -> financeNextTab locale
            FinancePreviousTab -> financePreviousTab locale
            FinancePrevious -> financePrevious locale
            FinanceNext -> financeNext locale
            FinancePagePrevious -> financePagePrevious locale
            FinancePageNext -> financePageNext locale
            FinanceFilter -> financeFilter locale
            FinanceApprove -> financeApprove locale
            FinanceExplain -> financeExplain locale
            FinanceOpenMaster -> financeMasterData locale
            FinanceOpenManagement -> financeManagement locale
            FinanceOpenExport -> financeExport locale
            FinanceHelp -> financeHelp locale
            FinanceClose -> financeBack locale
            FinanceQuit -> financeQuit locale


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
            ManagementDraftOccurrence -> [bind 'd']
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
            ManagementDraftOccurrence -> managementDraftOccurrence locale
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


filterLabelText :: Language -> Text
filterLabelText lang = filterLabel (localeOf lang)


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


{- | マスタ画面のキー。編集の操作はタブごとに使えるものだけを受け付け、案内にも出す。
仕訳辞書は追加・変更・使用の停止と再開に加え、下書きへの展開（MS8）を受け付ける。
-}
masterKeys :: Language -> MasterTab -> ScreenKeys MasterKey
masterKeys lang tab = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            NextTab -> [bind Vty.KRight, bind '\t']
            PreviousTab -> [bind Vty.KLeft, bind Vty.KBackTab]
            MasterPrevious -> [bind Vty.KUp, bind 'k']
            MasterNext -> [bind Vty.KDown, bind 'j']
            AddItem -> on [OfficesTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'n'
            EditItem -> on [OfficesTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'e'
            ToggleItem -> on [OfficesTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'd'
            MakePrimary -> on [OfficesTab] 'p'
            MoveItem -> on [AccountsTab] 'v'
            AddSubItem -> on [AccountsTab] 'b'
            RequirementItem -> on [AccountsTab] 'o'
            ApplyItem -> on [TemplatesTab] 'a'
            LinkEvidenceItem -> on [ContractsTab] 'l'
            UnlinkEvidenceItem -> on [ContractsTab] 'u'
            ScheduleItem -> on [ContractsTab, DeadlinesTab] 's'
            CompleteItem -> on [DeadlinesTab] 'c'
            MasterHelp -> [bind '?']
            CloseMaster -> [bind Vty.KEsc, masterKey]
            QuitFromMaster -> [bind 'q']
        on tabs c = [bind c | tab `elem` tabs]
        say = \case
            NextTab -> masterNextTab locale
            PreviousTab -> masterPreviousTab locale
            MasterPrevious -> masterPrevious locale
            MasterNext -> masterNext locale
            AddItem -> masterAdd locale
            EditItem -> masterChange locale
            ToggleItem
                | tab == OfficesTab -> masterToggleClose locale
                | tab == ContractsTab -> masterToggleTerminate locale
                | otherwise -> masterToggleStopResume locale
            MakePrimary -> masterMakePrimary locale
            MoveItem -> masterMove locale
            AddSubItem -> masterAddSubAccount locale
            RequirementItem -> masterSubAccountRequired locale
            ApplyItem -> masterApplyTemplate locale
            LinkEvidenceItem -> masterLinkEvidence locale
            UnlinkEvidenceItem -> masterUnlinkEvidence locale
            ScheduleItem -> masterSchedule locale
            CompleteItem -> masterCompleteDeadline locale
            MasterHelp -> masterHelp locale
            CloseMaster -> masterBack locale
            QuitFromMaster -> masterQuit locale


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


-- | 探索検索の画面（文字は探す言葉の欄に入る）。
exploreKeys :: Language -> ScreenKeys ExploreKey
exploreKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            RunSearch -> [ctrl 's']
            NextCandidate -> [bind Vty.KDown]
            PreviousCandidate -> [bind Vty.KUp]
            OpenCandidate -> [bind Vty.KEnter]
            CloseExplore -> [bind Vty.KEsc]
        say = \case
            RunSearch -> exploreSearch locale
            NextCandidate -> exploreNext locale
            PreviousCandidate -> explorePrevious locale
            OpenCandidate -> exploreOpen locale
            CloseExplore -> exploreBack locale


-- | 説明の画面（根拠をたどる）のキー。
explainKeys :: Language -> ScreenKeys ExplainKey
explainKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            ExplainPrevious -> [bind Vty.KUp, bind 'k']
            ExplainNext -> [bind Vty.KDown, bind 'j']
            ExplainPagePrevious -> [bind Vty.KPageUp]
            ExplainPageNext -> [bind Vty.KPageDown]
            ExplainFollow -> [bind Vty.KEnter, bind Vty.KRight]
            ExplainBack -> [bind Vty.KEsc, bind Vty.KLeft]
            ExplainHelp -> [bind '?']
            ExplainQuit -> [bind 'q']
        say = \case
            ExplainPrevious -> explainPrevious locale
            ExplainNext -> explainNext locale
            ExplainPagePrevious -> explainPagePrevious locale
            ExplainPageNext -> explainPageNext locale
            ExplainFollow -> explainFollow locale
            ExplainBack -> explainBack locale
            ExplainHelp -> explainHelp locale
            ExplainQuit -> explainQuit locale


timelineKeys :: Language -> ScreenKeys TimelineKey
timelineKeys lang = ScreenKeys keys say
    where
        locale = localeOf lang
        keys = \case
            TimelinePrevious -> [bind Vty.KUp, bind 'k']
            TimelineNext -> [bind Vty.KDown, bind 'j']
            TimelinePagePrevious -> [bind Vty.KPageUp]
            TimelinePageNext -> [bind Vty.KPageDown]
            TimelineFold -> [bind Vty.KEnter]
            TimelineNextDue -> [bind 'n']
            TimelineRecord -> [bind 't']
            TimelineEntry -> [bind 'x']
            TimelineHelp -> [bind '?']
            TimelineBack -> [bind Vty.KEsc]
            TimelineQuit -> [bind 'q']
        say = \case
            TimelinePrevious -> schedulePrevious locale
            TimelineNext -> scheduleNext locale
            TimelinePagePrevious -> schedulePagePrevious locale
            TimelinePageNext -> schedulePageNext locale
            TimelineFold -> scheduleFold locale
            TimelineNextDue -> scheduleNextDue locale
            TimelineRecord -> scheduleRecord locale
            TimelineEntry -> scheduleEntry locale
            TimelineHelp -> scheduleHelp locale
            TimelineBack -> scheduleBack locale
            TimelineQuit -> scheduleQuit locale


-- | 選んだ記録の説明を開くキー（どの一覧でも同じ）。
explainKey :: Binding
explainKey = bind 'x'


{- | 下部の案内：キー（複数なら @/@ で区切る）と説明の組。
狭い端末では後ろから省くので、残りの操作を調べられるヘルプを先頭に置く。
-}
hintParts :: [([Binding], Text)] -> [Text]
hintParts hints = map part (forHelp <> others)
    where
        (forHelp, others) = partition ((bind '?' `elem`) . fst) hints
        part (bs, d) = T.intercalate "/" (nubOrd (map keyName bs)) <> " " <> d


-- | 矢印のキーは記号で、それ以外は Brick の表記で示す。
keyName :: Binding -> Text
keyName b
    | b == bind Vty.KUp = "↑"
    | b == bind Vty.KDown = "↓"
    | b == bind Vty.KLeft = "←"
    | b == bind Vty.KRight = "→"
    | b == ctrl ' ' || b == ctrl '@' = "Ctrl+Space"
    | otherwise = ppBinding b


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


-- | 送信・適用のキー（Ctrl+S）。Enter は IME の変換確定と衝突するため使わない。
isSubmitKey :: Vty.Key -> [Vty.Modifier] -> Bool
isSubmitKey key mods = key == Vty.KChar 's' && mods == [Vty.MCtrl]
