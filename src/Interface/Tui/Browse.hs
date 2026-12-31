-- | 仕訳・マスタ・絞り込み・設定の画面のキー
module Interface.Tui.Browse
    ( browse
    , filtering
    , confirming
    , viewing
    , setting
    )
where

import Brick.Main (halt)
import Brick.Types (BrickEvent (..), EventM, nestEventM')
import Brick.Widgets.Edit (Editor, editorText, getEditContents, handleEditorEvent)
import Control.Monad (void)
import Control.Monad.State.Strict (put)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Application.Command.Journal.PostJournal (postJournal)
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Resolve.Reference.Node (resolveNodeRef)
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Deadline.List (paidByMatchingText)
import Interface.Catalog.Journal.JournalList (JournalText (..), journalText)
import Interface.Catalog.Keys (isSubmitKey, journalKeys, masterKeys, settingsKeys)
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Journal.ReverseJournal (reversalFields)
import Interface.Controller.Master.MasterList
    ( MasterKey (..)
    , MasterTab (..)
    , moveSelection
    , nextTab
    , previousTab
    )
import Interface.Controller.Preferences.Settings
    ( Direction (..)
    , SettingsKey (..)
    , SettingsRow
    , adjust
    , moveRow
    )
import Interface.Controller.Transaction.RecordTransaction (transactionFields)
import Interface.Forms
import Interface.Preferences (Preferences (..), savePreferences)
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.Journal.JournalList (RowView (..))
import Interface.Presenter.Master.MasterList
    ( MasterItem (ContractItem, PaymentItem)
    , MasterScreen (..)
    )
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Preferences.Settings (presentPreferencesError, presentSaved)
import Interface.Presenter.Traceability.Explain (ExplainSubject (..))
import Interface.Tui.Explain
import Interface.Tui.Explore
import Interface.Tui.Screen
import Interface.Tui.SignIn
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.ContractView (ContractRow (rowContract))


-- | 仕訳の画面のキー。
browse :: Tui -> Vty.Key -> EventM Name Tui ()
browse t key = void $ dispatch (journalKeys (language t)) key [] \case
    Quit -> halt
    JournalNext -> put t {selected = min (length (rows t) - 1) (selected t + 1)}
    JournalPrevious -> put t {selected = max 0 (selected t - 1)}
    NewTransaction ->
        put t {mode = fillOut TransactionForm ToJournal (transactionFields (today t)), notice = Nothing}
    ReverseSelected -> case drop (selected t) (rows t) of
        row : _ ->
            put
                t {mode = fillOut ReversalForm ToJournal (reversalFields (rowRef row) (today t)), notice = Nothing}
        [] -> pure ()
    ExplainSelected -> case drop (selected t) (rows t) of
        row : _
            | Right ref <- resolveNodeRef (bookState t) (rowRef row) -> explain t (RecordSubject ref)
        _ -> pure ()
    OpenFinance -> put t {mode = ViewingFinance DashboardTab 0, notice = Nothing}
    OpenManagement -> put (openManagement t)
    OpenExport -> put (openExport t)
    FilterJournal ->
        put
            t {
                mode = Filtering JournalFilterTarget (editorText FilterField (Just 1) (journalQuery t))
                , notice = Nothing
                }
    JournalPageNext ->
        put t {selected = min (max 0 (length (rows t) - 1)) (selected t + 10)}
    JournalPagePrevious -> put t {selected = max 0 (selected t - 10)}
    ApproveSelected -> case drop (selected t) (rows t) of
        row : _
            | rowDraft row -> put t {mode = Confirming (rowRef row) Browsing, notice = Nothing}
        _ -> pure ()
    StartSignIn -> signInHere t
    StartSignOut -> signOutHere t
    JournalHelp -> put t {helpOpen = True}
    OpenSettings -> put t {mode = Setting minBound (prefs t), notice = Nothing}
    OpenMasterFromJournal -> put (openMaster t)
    -- 準備完了の知らせを受けるまでは開かず、進み具合か使えない理由を示す（FR-SRH-013）
    OpenExplore -> case explorer t of
        Right _ -> put t {mode = Exploring (editorText ExploreField (Just 1) mempty) [] [] 0, notice = Nothing}
        Left said -> put t {notice = Just said}


-- | 絞り込みの入力。
filtering
    :: Tui -> FilterTarget -> Editor Text Name -> Vty.Key -> [Vty.Modifier] -> EventM Name Tui ()
filtering t target editor key mods
    | isSubmitKey key mods =
        let
            query = T.strip (T.concat (getEditContents editor))
        in
            case target of
                JournalFilterTarget -> put t {journalQuery = query, selected = 0, mode = Browsing}
                FinanceFilterTarget tab _ ->
                    put t {financeQuery = query, mode = ViewingFinance tab 0}
    | key == Vty.KEsc = case target of
        JournalFilterTarget -> put t {mode = Browsing}
        FinanceFilterTarget tab row -> put t {mode = ViewingFinance tab row}
    | key == Vty.KEnter = pure ()
    | otherwise = do
        edited <- nestEventM' editor (handleEditorEvent (VtyEvent (Vty.EvKey key mods)))
        put t {mode = Filtering target edited}


-- | 下書きを確定するかの確認。
confirming :: Tui -> Text -> Mode -> Vty.Key -> EventM Name Tui ()
confirming t ref back key = case key of
    Vty.KEsc -> put t {mode = back, notice = Nothing}
    Vty.KEnter -> transit t RecordingTransaction do
        result <-
            runUseCase (openedBook t) (\env s -> postJournal env s (PostJournalRequest ref [] Nothing))
        pure \current -> case result of
            Right (next, _) ->
                current {
                    openedBook = next
                    , mode = back
                    , notice =
                        Just
                            ( Notice
                                Succeeded
                                [journalText (language current) (Approved ref)]
                            )
                    }
            Left err ->
                current {
                    mode = back
                    , notice =
                        Just
                            ( presentFailure
                                (language current)
                                (labelsFor (bookState current))
                                err
                            )
                    }
    _ -> pure ()


-- | マスタ画面のキー。
viewing :: Tui -> MasterTab -> Int -> Vty.Key -> EventM Name Tui ()
viewing t tab row key = void $ dispatch (masterKeys (language t) tab) key [] \case
    NextTab -> put t {mode = Viewing (nextTab tab) 0}
    PreviousTab -> put t {mode = Viewing (previousTab tab) 0}
    MasterNext -> put t {mode = Viewing tab (moveSelection count 1 row)}
    MasterPrevious -> put t {mode = Viewing tab (moveSelection count (-1) row)}
    MasterHelp -> put t {helpOpen = True}
    CloseMaster -> put t {mode = Browsing, notice = Nothing}
    QuitFromMaster -> halt
    ScheduleItem -> case itemAt screen row of
        Just (ContractItem _ shownContract _) -> openSchedule t (rowContract shownContract)
        Just (PaymentItem _ contract) -> openSchedule t contract
        _ -> pure ()
    CompleteItem
        | Just (PaymentItem _ _) <- itemAt screen row ->
            put t {notice = Just (Notice Failed [paidByMatchingText (language t)])}
    -- 編集の操作：選んだ行の項目の入力欄を開き、閉じたらこの行に戻る（FR-MST-008）
    action -> case masterForm (today t) tab (itemAt screen row) action of
        Just (Opening kind fields) -> put t {mode = fillOut kind (ToMaster tab row) fields, notice = Nothing}
        Nothing -> pure ()
    where
        screen = master t tab
        count = length (masterRows screen)


-- | 編集中の設定は保存せずに捨ててマスタ画面を開く
setting :: Tui -> SettingsRow -> Preferences -> Vty.Key -> EventM Name Tui ()
setting t row draft key = void $ dispatch (settingsKeys (language t)) key [] \case
    SettingsHelp -> put t {helpOpen = True}
    CancelSettings -> put t {mode = Browsing, notice = Nothing}
    SettingsPrevious -> put t {mode = Setting (moveRow Previous row) draft}
    SettingsNext -> put t {mode = Setting (moveRow Next row) draft}
    ValuePrevious -> put t {mode = Setting row (adjust (map fst (actorNames t)) row Previous draft)}
    ValueNext -> put t {mode = Setting row (adjust (map fst (actorNames t)) row Next draft)}
    OpenMasterFromSettings -> put (openMaster t)
    SaveSettings -> transit t SavingSettings do
        saved <- savePreferences (prefsFile t) draft
        -- 保存できなくても、終了するまでは選んだ設定を使う（そのことを知らせる）
        pure \current ->
            current {
                prefs = draft
                , mode = Browsing
                , notice = Just (either (presentPreferencesError lang) (const (presentSaved lang)) saved)
                }
        where
            lang = prefLanguage draft
