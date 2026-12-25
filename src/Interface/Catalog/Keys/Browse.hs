{-# LANGUAGE TemplateHaskell #-}

-- | 文言：記録の一覧（仕訳・財務・マスタ・探索・説明・予定）のキー（正本は @messages/keys/browse/@）。
module Interface.Catalog.Keys.Browse
    ( journalKeys
    , financeKeys
    , filterLabelText
    , masterKeys
    , exploreKeys
    , explainKeys
    , timelineKeys
    )
where

import Brick.Keybindings (bind, ctrl)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys.Common
import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.Timeline (TimelineKey (..))
import Interface.Controller.Finance.FinanceList (FinanceKey (..))
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Keys (ScreenKeys (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Search.Explore (ExploreKey (..))
import Interface.Controller.Traceability.Browse (ExplainKey (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/keys/browse"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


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


filterLabelText :: Language -> Text
filterLabelText lang = filterLabel (localeOf lang)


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
            AddItem -> on [OfficesTab, DepartmentsTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'n'
            EditItem -> on [OfficesTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'e'
            ToggleItem -> on [OfficesTab, DepartmentsTab, AccountsTab, CounterpartiesTab, TemplatesTab, ContractsTab] 'd'
            MakePrimary -> on [OfficesTab] 'p'
            MoveItem -> on [DepartmentsTab, AccountsTab] 'v'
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
                | tab `elem` [OfficesTab, DepartmentsTab] -> masterToggleClose locale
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
