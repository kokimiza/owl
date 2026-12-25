-- | TUI のアプリケーション：画面の状態とキー操作を、コントローラー・セッション・プレゼンター・View につなぐ。
module Interface.Tui
    ( FormKind (..)
    , submit
    , NetworkFeed (..)
    , Indexer
    , TuiEvent (..)
    , indexing
    , transitResult
    , runTui
    , failLaunch
    , showUsage
    , failDevice
    )
where

import Brick.BChan (BChan, newBChan, writeBChan, writeBChanNonBlocking)
import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev, focusRing, focusRingCursor)
import Brick.Keybindings (handleKey)
import Brick.Main (App (..), continueWithoutRedraw, customMainWithDefaultVty, halt, showCursorNamed)
import Brick.Types (BrickEvent (..), EventM, Widget, nestEventM')
import Brick.Widgets.Core
    ( Padding (..)
    , fill
    , padBottom
    , txt
    , vBox
    )
import Brick.Widgets.Edit
    ( Editor
    , applyEdit
    , editorText
    , getEditContents
    , handleEditorEvent
    , renderEditor
    )
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
    ( MVar
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    , takeMVar
    , tryPutMVar
    , tryTakeMVar
    )
import Control.DeepSeq (NFData)
import Control.Exception
    ( SomeAsyncException
    , SomeException
    , bracket
    , evaluate
    , finally
    , fromException
    , throwIO
    , tryJust
    )
import Control.Monad (forever, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (get, put)
import Data.Foldable (traverse_)
import Data.List (findIndex)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.LocalTime (TimeZone, getZonedTime, localDay, zonedTimeToLocalTime, zonedTimeZone)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Zipper qualified as Zipper
import Data.UUID.Types qualified as UUID
import Graphics.Vty qualified as Vty

import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Management.DraftOccurrence (draftOccurrence)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Management.DraftOccurrence
    ( DraftOccurrenceRequest (..)
    , responseOccurrenceEntry
    )
import Application.Port.Management.DraftReversal (DraftReversalRequest (..), responseReversalEntry)
import Application.Port.Resolve.Reference (displayEntryIn, displayRecurringIn, resolveNodeRef)
import Domain.Actor (ActorId)
import Domain.Actor.Approval (ActorClaim (Registered, SignedIn))
import Domain.Book (BookState, bookIdentity, bookLedger, bookManagement)
import Domain.Book.Settings (BookInput (..), bookContents)
import Domain.Book.Transaction (TxHeader (txId))
import Domain.Contract (contractContent, contractId, contractTitle)
import Domain.Ledger.JournalEntry (entryId)
import Domain.Management (budgetEditions, budgetId, findAllBudgets)
import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.Actor (Actor (..), claimedActor, declaredUser)
import Domain.Shared.Id (Id (..), Kind (KTx), parseId)
import Domain.Shared.Ref (EntityRef (RefJournal))
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Actor.Phone (PhoneText (..), phoneText)
import Interface.Catalog.Contract.Schedule
    ( sayNoEntryMatched
    , sayNoRecord
    , sayNoTerms
    , sayRecordTitle
    , sayTimelineHeading
    )
import Interface.Catalog.Deadline.List (paidByMatchingText)
import Interface.Catalog.Export.Wizard
    ( WizardText (..)
    , defaultDestinationName
    , wizardText
    )
import Interface.Catalog.Header (crumbSeparator, versionLabel)
import Interface.Catalog.Journal.JournalList (JournalText (..), journalText)
import Interface.Catalog.Keys
    ( confirmApproveText
    , confirmTitleText
    , explainKeys
    , exploreKeys
    , filterLabelText
    , financeKeys
    , formKeys
    , helpCloseKeysText
    , helpCloseText
    , helpSections
    , helpTitleText
    , hintParts
    , isHelpCloseKey
    , isSubmitKey
    , journalKeys
    , lookupKeys
    , managementKeys
    , masterKeys
    , settingsKeys
    , timelineKeys
    , wizardKeys
    )
import Interface.Catalog.Language (Language)
import Interface.Catalog.Launch (deviceUnusableText, helpHintText, launchErrorText, usageText)
import Interface.Catalog.Management.Recurring (showDraftMade)
import Interface.Catalog.Management.Reversal (sayDraftMade)
import Interface.Catalog.Retro (blankChar)
import Interface.Catalog.Search.Explore (noAnswerText, queryLabelText, selectedMarkText, titleText)
import Interface.Catalog.Traceability.Explain (explainHeadingText)
import Interface.Cli (LaunchError (..), Misuse (..), defaultExploreLimit)
import Interface.Controller.Book.CreateBook (bookFields, bookUseCase)
import Interface.Controller.Book.Recovery (recoveryFields)
import Interface.Controller.Contract.Timeline
import Interface.Controller.Export.Wizard
    ( WizardKey (..)
    , WizardState (..)
    , cyclePeriod
    , cyclePurpose
    , defaultWizard
    , moveWizardRow
    )
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.History.Manage (recordedLines)
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Journal.ReverseJournal (reversalFields)
import Interface.Controller.Keys
    ( HelpScreen (..)
    , ScreenKeys
    , keyHints
    , screenDispatcher
    )
import Interface.Controller.Management.Budget
    ( ManagementKey (..)
    , ManagementSelection (..)
    , ManagementTab (..)
    , cycleSelection
    , defaultSelection
    , nextManagementTab
    , previousManagementTab
    )
import Interface.Controller.Master.Lookup (Lookup, LookupKey (..), suggestionLimit)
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
import Interface.Controller.Search.Explore (Asker, ExploreKey (..), Indexer)
import Interface.Controller.Subject (declaredName)
import Interface.Controller.Traceability.Browse
import Interface.Controller.Transaction.RecordTransaction (transactionFields, transactionRequest)
import Interface.Forms
import Interface.Preferences
    ( Preferences (..)
    , loadChosenPreferences
    , loadLanguage
    , preferencesFile
    , savePreferences
    , sessionLength
    )
import Interface.Presenter.Activity (Completion (..), presentActivity, presentCompletion)
import Interface.Presenter.Actor.Manage (presentActorFailure)
import Interface.Presenter.Actor.Phone
    ( PhoneAsk (..)
    , PhoneProgress
    , advancePhone
    , beginPhone
    , localClock
    , presentPhone
    , presentSubject
    )
import Interface.Presenter.Book.Maintenance (Outcome (outcomeNotice))
import Interface.Presenter.Contract.Timeline
    ( TimelineRow (..)
    , TimelineScreen (tlRows)
    , presentTimeline
    , timelineRows
    )
import Interface.Presenter.Export.Export (presentExportFileError, presentExportWarnings)
import Interface.Presenter.Export.Wizard (WizardScreen (..), presentWizard)
import Interface.Presenter.Failure
    ( labelsFor
    , plainLabels
    , presentFailure
    , presentFieldErrors
    )
import Interface.Presenter.Finance.FinanceList
    ( FinanceRow (..)
    , FinanceScreen (..)
    , presentFinance
    )
import Interface.Presenter.Journal.JournalList
    ( JournalScreen (..)
    , RowView (..)
    , presentJournal
    )
import Interface.Presenter.Management.Budget (ManagementScreen (..), presentManagement)
import Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..), presentLookup)
import Interface.Presenter.Master.MasterList
    ( MasterItem (ContractItem, PaymentItem)
    , MasterRow (..)
    , MasterScreen (..)
    , presentMaster
    )
import Interface.Presenter.Network.Pulse (PulsePanel (..), Source (..), isPulseMoving, presentPulse)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Preferences.Settings
    ( SettingsScreen (..)
    , presentPreferencesError
    , presentSaved
    , presentSettings
    )
import Interface.Presenter.Search.Explore
    ( ExploreHitView (..)
    , ExploreTarget (..)
    , Freshness (..)
    , presentExploreHeader
    , presentExploreHits
    , presentIndexing
    , presentNotReady
    , presentQueryError
    , presentUnavailable
    )
import Interface.Presenter.Traceability.Explain
    ( ExplainRow
    , ExplainSubject (..)
    , presentExplainRows
    , presentTraceError
    )
import Interface.Presenter.Transaction.RecordTransaction (presentTransactionConfirmation)
import Interface.View.Actor.Phone (drawPhone)
import Interface.View.Contract.Timeline (drawTimeline)
import Interface.View.Export.Wizard (drawWizard)
import Interface.View.Finance.FinanceList (drawFinance)
import Interface.View.Form (belowField, drawForm, withPreface)
import Interface.View.Header (belowHeader, drawHeader)
import Interface.View.Journal.JournalList (drawJournal)
import Interface.View.Management.Budget (drawManagement)
import Interface.View.Master.Lookup (drawLookup, drawSuggestions)
import Interface.View.Master.MasterList (drawMaster)
import Interface.View.Name (Name (..))
import Interface.View.Network.Pulse (drawPulse)
import Interface.View.Notice (drawFooter)
import Interface.View.Preferences.Settings (drawSettings)
import Interface.View.Retro (emptyState, helpOverlay, sectionHeading)
import Interface.View.Search.Explore (drawExplore)
import Interface.View.Theme (attributes, borderStyleFor)
import Interface.View.Traceability.Browse (drawBrowse)
import Paths_owl (version)
import Query.ActorView (ActorView (..), CredentialView (..), actorViews, subjectView)
import Query.ContractView (ContractRow (rowContract))
import Query.ExploratorySearch
    ( ExploreUnavailable (..)
    , SearchDocument
    , matchCandidates
    , mkExploreQuery
    , projectDocuments
    )
import Query.Export (ExportDocument (..))
import Query.ManagementView
    ( ManagementOptions (..)
    , managementOccurrences
    , managementOptions
    , managementReversals
    )
import Query.NetworkPulse
    ( EngineStop
    , NetworkPulseView
    , Telemetry (Checked)
    , emptyPulse
    , loseEngine
    , observe
    )
import Query.RecurringView (rovOccurrence)
import Query.ReversalView (rpvEntry)
import Query.ScheduleView (scheduleViews, viewContract, viewLines)
import Query.Traceability
    ( NodeRef (EntityNode)
    , TraceProjection
    , projectTrace
    )

import Interface.View.Retro qualified as Retro


-- | 入力欄の画面を閉じたとき（取消・送信の成功）に戻る画面。
data Back = ToJournal | ToMaster MasterTab Int


backMode :: Back -> Mode
backMode = \case
    ToJournal -> Browsing
    ToMaster tab row -> Viewing tab row


-- | 入力欄の画面で選んでいる一覧（FR-MST-007）：欄の下の候補か、重ねて開いたマスタ。選んでいる位置を持つ。
data Picking = Suggesting Int | Consulting Int


data Mode where
    Browsing :: Mode
    Filling
        :: Ord f => FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe Picking -> Mode
    -- | 編集中の設定（画面にはその場で反映し、Esc で戻す）。
    Setting :: SettingsRow -> Preferences -> Mode
    -- | マスタ画面：選んだタブと、表の中で選んだ行。
    Viewing :: MasterTab -> Int -> Mode
    -- | 探索検索の画面：探す言葉の欄、見出し行、候補、選んだ候補。
    Exploring :: Editor Text Name -> [Text] -> [ExploreHitView] -> Int -> Mode
    -- | 取引の記録の確認画面：入力欄へ戻れるよう、入力の状態と確認行を持つ。
    ConfirmingForm
        :: Ord f => FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> [Text] -> Mode
    -- | 財務画面：タブと選んだ行。
    ViewingFinance :: FinanceTab -> Int -> Mode
    -- | 管理会計画面：タブ・選んだ行・対象の選択（期間・科目・部門・予算と版）。
    ViewingManagement :: ManagementTab -> Int -> ManagementSelection -> Mode
    -- | 出力ウィザード：目的・期間の選択と保存場所の入力欄。
    Exporting :: WizardState -> Editor Text Name -> Mode
    -- | 説明の画面：帳簿の関係・通った対象・戻る画面。
    Explaining :: TraceProjection -> Trail -> Mode -> Mode
    -- | 返済の予定の画面：予定と開いたまとまり・選んだ行、戻る画面。
    Scheduling :: Timeline [Text] -> Mode -> Mode
    -- | 絞り込みの入力（対象と欄）。
    Filtering :: FilterTarget -> Editor Text Name -> Mode
    -- | 確認画面：確定（承認）する下書きの短縮 ID と戻り先。
    Confirming :: Text -> Mode -> Mode


data FilterTarget = JournalFilterTarget | FinanceFilterTarget FinanceTab Int


-- | 探索検索の索引の状態（FR-SRH-013）。
data Finder
    = -- | 準備中：索引に加えた件数と対象の件数
      Preparing Int Int
    | -- | 準備完了：索引にした射影と問い合わせの口
      Prepared [SearchDocument] Asker
    | Unprepared ExploreUnavailable


data Tui = Tui {
    openedBook :: OpenBook
    , mode :: Mode
    , selected :: Int
    , notice :: Maybe Notice
    , today :: Day
    , pulse :: NetworkPulseView
    , source :: Source
    , clock :: UTCTime
    , frame :: Int
    , prefs :: Preferences
    , prefsFile :: FilePath
    , pending :: Maybe (Activity, UTCTime)
    -- ^ 待っている遷移と、待ち始めた時刻
    , completed :: Maybe Completion
    -- ^ 最後に終わった遷移と、かかった時間（設計書 11.7.3）
    , helpOpen :: Bool
    -- ^ ヘルプ（キー案内の一覧）を重ねて開いているか
    , events :: BChan TuiEvent
    , finder :: Finder
    , journalQuery :: Text
    , financeQuery :: Text
    , projections :: MVar [SearchDocument]
    -- ^ 索引を作り直させる射影（索引の準備のスレッドが受け取る）
    , phone :: Maybe PhoneProgress
    -- ^ スマートフォンでの確認を待つ間に重ねる画面（設計書 11.7.4）
    , phoneStop :: MVar ()
    -- ^ 確認をやめる合図
    , signedInUntil :: Maybe UTCTime
    -- ^ サインインの期限
    , timeZone :: TimeZone
    }


{- | 画面の外から届く出来事：時間の経過、hushway の通信の様子・停止、待っていた遷移の結果と、
遷移の処理の不具合（画面のスレッドで投げ直す）、探索検索の索引の準備の進み具合・準備完了・失敗、
スマートフォンでの確認の始まり・進み具合・終わり。
-}
data TuiEvent
    = Tick
    | Heard Telemetry
    | Lost EngineStop
    | Finished (Tui -> Tui)
    | Crashed SomeException
    | Indexing Int Int
    | Explorable [SearchDocument] Asker
    | Unexplorable ExploreUnavailable
    | PhoneAsked PhoneAsk
    | PhoneStepped PhoneStep
    | PhoneClosed


fillOut :: Ord f => FormKind f -> Back -> [(f, Text)] -> Mode
fillOut kind back fields =
    Filling
        kind
        back
        (focusRing names)
        [(field, editorText n (Just 1) value) | (n, (field, value)) <- zip names fields]
        Nothing
    where
        names = map FieldName [0 .. length fields - 1]


-- | 画面に使う設定（設定の編集中は編集中の値）。
shown :: Tui -> Preferences
shown t = case mode t of
    Setting _ draft -> draft
    _ -> prefs t


language :: Tui -> Language
language = prefLanguage . shown


bookState :: Tui -> BookState
bookState = openedState . openedBook


journal :: Tui -> JournalScreen
journal t =
    presentJournal (language t) (bookName . bookContents <$> bookIdentity state) (journalQuery t) state
    where
        state = bookState t


rows :: Tui -> [RowView]
rows = screenRows . journal


finance :: Tui -> FinanceTab -> FinanceScreen
finance t tab = presentFinance (language t) (today t) tab (financeQuery t) (bookState t)


management :: Tui -> ManagementTab -> ManagementSelection -> ManagementScreen
management t tab selection =
    presentManagement (language t) (today t) tab selection (bookState t)


-- | 管理会計画面を開く（最初は予算予実、選択は全件）。
openManagement :: Tui -> Tui
openManagement t =
    t {mode = ViewingManagement BudgetTab' 0 defaultSelection, notice = Nothing}


-- | 出力ウィザードを開く（保存場所の既定は帳簿フォルダの外）。
openExport :: Tui -> Tui
openExport t =
    t {
        mode =
            Exporting
                defaultWizard
                ( editorText
                    FilterField
                    (Just 1)
                    ( T.pack
                        ( takeDirectory (openedRoot (openedBook t))
                            </> T.unpack (defaultDestinationName 0)
                        )
                    )
                )
        , notice = Nothing
        }


wizard :: Tui -> WizardState -> Editor Text Name -> WizardScreen
wizard t state editor =
    presentWizard
        (language t)
        (today t)
        state
        (T.concat (getEditContents editor))
        projection
        (bookState t)
    where
        projection =
            either
                (const Nothing)
                Just
                (projectTrace [(header, toList' events) | (header, events) <- openedTxHistory (openedBook t)])
        toList' = foldr (:) []


helpScreenOf :: Mode -> HelpScreen
helpScreenOf = \case
    Browsing -> JournalHelpScreen
    ViewingFinance _ _ -> FinanceHelpScreen
    ViewingManagement {} -> ManagementHelpScreen
    Exporting {} -> ExportHelpScreen
    Viewing _ _ -> MasterHelpScreen
    Setting _ _ -> SettingsHelpScreen
    Filling _ _ _ _ (Just _) -> LookupHelpScreen
    Filling {} -> FormHelpScreen
    Exploring {} -> ExploreHelpScreen
    Explaining {} -> ExplainHelpScreen
    Scheduling {} -> ScheduleHelpScreen
    ConfirmingForm {} -> FormHelpScreen
    Filtering _ _ -> JournalHelpScreen
    Confirming _ back -> helpScreenOf back


explained :: Tui -> TraceProjection -> Trail -> [ExplainRow]
explained t projection (Trail ((subject, _) :| _)) =
    presentExplainRows (language t) (bookState t) projection subject


txIds :: Tui -> [Id 'KTx]
txIds t = [txId header | (header, _) <- openedTxHistory (openedBook t)]


master :: Tui -> MasterTab -> MasterScreen
master t tab = presentMaster (language t) (today t) tab (bookState t)


-- | マスタ画面を開く（最初は科目のタブ）。
openMaster :: Tui -> Tui
openMaster t = t {mode = Viewing AccountsTab 0, notice = Nothing}


-- | 表の @row@ 行目の項目（見出しの行なら 'Nothing'）。
itemAt :: MasterScreen -> Int -> Maybe MasterItem
itemAt screen row = case drop row (masterRows screen) of
    ItemRow item _ : _ -> Just item
    _ -> Nothing


hasBook :: Tui -> Bool
hasBook = not . isNothing . bookIdentity . bookState


-- | 選んでいる欄の位置・欄が受けるマスタ・打った文字（マスタを受けない欄なら 'Nothing'）。
lookupContext
    :: FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe (Int, Lookup, Text)
lookupContext kind ring fields = case focusGetCurrent ring of
    Just (FieldName i) -> case drop i fields of
        (field, editor) : _ -> (i,,T.strip (T.concat (getEditContents editor))) <$> fieldLookup kind field
        [] -> Nothing
    _ -> Nothing


-- | 欄の下に出す候補：打った文字から始まる項目（何も打っていなければ出さない）。
suggestions :: Tui -> Lookup -> Text -> [LookupItem]
suggestions t l typed
    | T.null typed = []
    | otherwise = take suggestionLimit (lookupItems (presentLookup (language t) l typed (bookState t)))


-- | 重ねて開くマスタ（全部の項目）。
consulted :: Tui -> Lookup -> LookupScreen
consulted t l = presentLookup (language t) l mempty (bookState t)


-- | 選んだ欄の値を、選んだ項目の値に置き換える（カーソルは末尾）。
fillIn :: Int -> Text -> [(f, Editor Text Name)] -> [(f, Editor Text Name)]
fillIn target value = zipWith put' [0 ..]
    where
        put' i (field, editor)
            | i == target =
                (field, applyEdit (const (Zipper.gotoEOL (Zipper.textZipper [value] (Just 1)))) editor)
            | otherwise = (field, editor)


app :: App Tui TuiEvent Name
app =
    App {
        appDraw = draw
        , appChooseCursor = \t -> case mode t of
            Filling _ _ ring _ _ -> focusRingCursor (const ring) t
            Exploring {} -> showCursorNamed ExploreField
            Filtering _ _ -> showCursorNamed FilterField
            _ -> const Nothing
        , appHandleEvent = handle
        , appStartEvent = startSignIn
        , appAttrMap = attributes . prefTheme . shown
        }


draw :: Tui -> [Widget Name]
draw t =
    [ helpOverlay
        (borderStyleFor theme)
        (helpTitleText lang)
        (helpSections lang (helpScreenOf (mode t)))
        (helpCloseKeysText lang)
        (helpCloseText lang)
        HelpList
    | helpOpen t
    ]
        <> [drawPhone theme (presentPhone lang progress) | Just progress <- [phone t]]
        <> [drawPulse 1 activities panel, drawFooter footer]
        <> underHeader case mode t of
            Browsing -> [drawJournal theme (journal t) (selected t) (notice t)]
            Filling kind _ ring fields picking ->
                let
                    context = lookupContext kind ring fields
                    form =
                        withPreface (formPreface lang kind) $
                            drawForm
                                theme
                                (formTitle lang kind)
                                ring
                                [(fieldLabel lang kind f, e) | (f, e) <- fields]
                                (notice t)
                    overlay = case (context, picking) of
                        (Just (_, l, _), Just (Consulting n)) -> [drawLookup theme (consulted t l) n]
                        (Just (i, l, typed), _) ->
                            [ belowField i (drawSuggestions theme items (suggesting picking))
                            | let
                                items = suggestions t l typed
                            , not (null items)
                            ]
                        (Nothing, _) -> []
                in
                    overlay <> [form]
            Setting row draft -> [drawSettings theme (presentSettings (actorNames t) row draft) (notice t)]
            Viewing tab row -> [drawMaster theme (master t tab) row (notice t)]
            ViewingFinance tab row -> [drawFinance theme (finance t tab) row (notice t)]
            ViewingManagement tab row selection ->
                [drawManagement theme (management t tab selection) row (notice t)]
            Exporting state editor ->
                [drawWizard theme (wizard t state editor) (wzRow state) editor (notice t)]
            Explaining projection trail@(Trail ((_, row) :| _)) _ ->
                [drawBrowse theme (explainHeadingText lang) (explained t projection trail) row (notice t)]
            Scheduling timeline _ ->
                let
                    screen =
                        presentTimeline lang (bookState t) (txIds t) (timelineSchedule timeline) (timelineOpened timeline)
                    detail = foldMap tlDetail (take 1 (drop (timelineSelected timeline) (tlRows screen)))
                in
                    [ drawTimeline
                        theme
                        screen
                        ( case timelineRecord timeline of
                            Just record -> (sayRecordTitle lang, record)
                            Nothing -> (T.concat (take 1 detail), drop 1 detail)
                        )
                        (timelineSelected timeline)
                        (notice t)
                    ]
            Filtering _ editor ->
                [ vBox
                    [ sectionHeading (borderStyleFor theme) (filterLabelText lang)
                    , renderEditor (txt . T.concat) True editor
                    ]
                ]
            Confirming _ _back ->
                [ Retro.panel (borderStyleFor theme) (confirmTitleText lang) (emptyState (confirmApproveText lang))
                ]
            ConfirmingForm _ _ _ _ confirmLines ->
                [ Retro.panel
                    (borderStyleFor theme)
                    (confirmTitleText lang)
                    (vBox (map txt confirmLines))
                ]
            Exploring editor header hits chosen ->
                [ drawExplore
                    theme
                    (queryLabelText lang)
                    editor
                    ( if null header && null hits
                        then [noAnswerText lang]
                        else
                            header
                                <> [ (if i == chosen then selectedMarkText lang else mempty)
                                        <> hitViewText hit
                                   | (i, hit) <- zip [0 ..] hits
                                   ]
                    )
                    (notice t)
                ]
    where
        lang = language t
        theme = prefTheme (shown t)
        lifetime = fromIntegral (prefPulseSeconds (shown t))
        -- 遷移を待つ行と、探索検索の索引の準備の行（FR-SRH-013）
        activities =
            catMaybes
                [ presentCompletion lang lifetime (clock t) =<< completed t
                , presentActivity lang (clock t) (frame t) <$> pending t
                , case finder t of
                    Preparing indexed total -> Just (presentIndexing lang (frame t) indexed total)
                    _ -> Nothing
                ]
        panel = presentPulse lang (source t) lifetime (clock t) (frame t) (pulse t)
        -- 右下の通信表示（行数＋状態）と最下行の操作案内の分だけ、画面の下部を空ける
        reserved = 1 + 1 + length (panelRows panel) + length activities
        -- 重ねる一覧は最上行の下へずらし、画面そのもの（最後のレイヤー）は最上行の下に並べる
        underHeader layers = case reverse layers of
            screen : overlays ->
                reverse (map belowHeader overlays)
                    <> [ padBottom (Pad reserved) $
                            vBox
                                [ drawHeader
                                    theme
                                    crumbSeparator
                                    (screenTitle (journal t) : crumbs (mode t))
                                    ( presentSubject
                                        lang
                                        (timeZone t)
                                        (signedInUntil t)
                                        (subjectView (bookState t) (openedActor (openedBook t)))
                                    )
                                    (versionLabel (T.pack (showVersion version)))
                                , screen
                                ]
                       , fill blankChar
                       ]
            [] -> [fill blankChar]
        -- 今いる画面までの道筋
        crumbs = \case
            Browsing -> [screenLabel (journal t)]
            Viewing tab _ ->
                let
                    m = master t tab
                in
                    masterTitle m : [name | (name, True) <- masterTabs m]
            Setting row draft -> [settingsTitle (presentSettings (actorNames t) row draft)]
            Exploring {} -> crumbs Browsing <> [titleText lang]
            Explaining _ _ back -> crumbs back <> [explainHeadingText lang]
            Scheduling _ back -> crumbs back <> [sayTimelineHeading lang]
            ConfirmingForm kind back _ _ _ -> crumbs (backMode back) <> [formTitle lang kind]
            ViewingFinance tab _ -> [financeTitle (finance t tab)]
            ViewingManagement tab _ selection -> [msTitle (management t tab selection)]
            Exporting state editor -> [wzTitle (wizard t state editor)]
            Filtering _ _ -> crumbs Browsing
            Confirming _ back -> crumbs back
            Filling kind back ring fields picking ->
                crumbs (backMode back)
                    <> [formTitle lang kind]
                    <> [ lookupTitleText (consulted t l)
                       | Just (Consulting _) <- [picking]
                       , Just (_, l, _) <- [lookupContext kind ring fields]
                       ]
        -- 操作の案内（最下行の左）
        footer = case mode t of
            Browsing -> screenHelp (journal t)
            Filling kind _ ring fields picking -> case picking of
                Just _ -> hintParts (keyHints (lookupKeys lang))
                Nothing -> hintParts (keyHints (formKeys lang (isJust (lookupContext kind ring fields))))
            Setting row draft -> settingsHelp (presentSettings (actorNames t) row draft)
            Viewing tab _ -> masterHelp (master t tab)
            Exploring {} -> hintParts (keyHints (exploreKeys lang))
            Explaining {} -> hintParts (keyHints (explainKeys lang))
            Scheduling {} -> hintParts (keyHints (timelineKeys lang))
            ConfirmingForm {} -> [confirmApproveText lang]
            ViewingFinance tab _ -> financeHelp (finance t tab)
            ViewingManagement tab _ selection -> msHelp (management t tab selection)
            Exporting state editor -> wzHelp (wizard t state editor)
            Filtering _ _ -> [filterLabelText lang]
            Confirming _ _ -> [confirmApproveText lang]
        suggesting = \case
            Just (Suggesting n) -> Just n
            _ -> Nothing


-- | 一定間隔の描き直しが要るか：遷移を待つ行・索引の準備の行・動いている通信の表示のどれかがあるとき。
isMoving :: Tui -> UTCTime -> Bool
isMoving t now =
    isJust (pending t)
        || preparing
        || maybe False (\done -> diffUTCTime now (completedAt done) <= lifetime) (completed t)
        || isPulseMoving lifetime now (pulse t)
    where
        lifetime = fromIntegral (prefPulseSeconds (shown t))
        preparing = case finder t of
            Preparing _ _ -> True
            _ -> False


handle :: BrickEvent Name TuiEvent -> EventM Name Tui ()
handle event = do
    t <- get
    case (mode t, event) of
        (_, AppEvent Tick) -> do
            now <- liftIO getCurrentTime
            let
                ended = sessionExpired now t
            put (if ended then expire t else t) {clock = now, frame = frame t + 1}
            -- 動くもの（待ちの行・索引の準備・通信の表示）がなければ描き直さない
            unless (isMoving t now || ended) continueWithoutRedraw
        (_, AppEvent (Heard tel)) -> do
            now <- liftIO getCurrentTime
            put t {clock = now, pulse = observe now tel (pulse t)}
        (_, AppEvent (Lost stop)) -> put t {pulse = loseEngine stop (pulse t)}
        (_, AppEvent (Finished done)) -> put (done t) {pending = Nothing}
        (_, AppEvent (Crashed e)) -> liftIO (throwIO e)
        (_, AppEvent (Indexing indexed total)) -> put t {finder = Preparing indexed total}
        (_, AppEvent (Explorable indexed ask)) -> put t {finder = Prepared indexed ask}
        (_, AppEvent (Unexplorable why)) -> put t {finder = Unprepared why}
        (_, AppEvent (PhoneAsked asked)) -> put t {phone = Just (beginPhone asked)}
        (_, AppEvent (PhoneStepped step)) -> put t {phone = advancePhone step <$> phone t}
        (_, AppEvent PhoneClosed) -> put t {phone = Nothing}
        -- スマートフォンでの確認は、待つ間もやめられる
        (_, VtyEvent (Vty.EvKey Vty.KEsc [])) | isJust (phone t) -> liftIO (void (tryPutMVar (phoneStop t) ()))
        -- 遷移を待つ間はキーを受け付けない（同じ操作を二重に送らない）
        (_, VtyEvent _) | isJust (pending t) -> pure ()
        -- ヘルプを開いている間は、閉じるキーだけを受け付ける（元の画面に戻る）
        (_, VtyEvent (Vty.EvKey key []))
            | helpOpen t ->
                if isHelpCloseKey key
                    then put t {helpOpen = False}
                    else pure ()
        (Browsing, VtyEvent (Vty.EvKey key [])) -> browse t key
        (Filling kind back ring fields picking, VtyEvent (Vty.EvKey key mods)) -> fillForm t kind back ring fields picking key mods
        (Setting row draft, VtyEvent (Vty.EvKey key [])) -> setting t row draft key
        (Viewing tab row, VtyEvent (Vty.EvKey key [])) -> viewing t tab row key
        (Exploring editor header hits chosen, VtyEvent (Vty.EvKey key mods)) -> exploring t editor header hits chosen key mods
        (Explaining projection trail back, VtyEvent (Vty.EvKey key [])) -> explaining t projection trail back key
        (Scheduling timeline back, VtyEvent (Vty.EvKey key [])) -> scheduling t timeline back key
        (ConfirmingForm kind back ring fields _confirmLines, VtyEvent (Vty.EvKey key [])) -> confirmingForm t kind back ring fields key
        (ViewingFinance tab row, VtyEvent (Vty.EvKey key [])) -> viewingFinance t tab row key
        (ViewingManagement tab row selection, VtyEvent (Vty.EvKey key [])) ->
            viewingManagement t tab row selection key
        (Exporting state editor, VtyEvent (Vty.EvKey key mods)) ->
            exporting t state editor key mods
        (Filtering target editor, VtyEvent (Vty.EvKey key mods)) -> filtering t target editor key mods
        (Confirming ref back, VtyEvent (Vty.EvKey key [])) -> confirming t ref back key
        _ -> pure ()
    where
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
        viewingFinance t tab row key = void $ dispatch (financeKeys (language t)) key [] \case
            FinanceNextTab -> put t {mode = ViewingFinance (nextFinanceTab tab) 0}
            FinancePreviousTab -> put t {mode = ViewingFinance (previousFinanceTab tab) 0}
            FinanceNext -> put t {mode = ViewingFinance tab (moveSelection count 1 row)}
            FinancePrevious -> put t {mode = ViewingFinance tab (moveSelection count (-1) row)}
            FinancePageNext -> put t {mode = ViewingFinance tab (moveSelection count 10 row)}
            FinancePagePrevious -> put t {mode = ViewingFinance tab (moveSelection count (-10) row)}
            FinanceFilter ->
                put
                    t {
                        mode =
                            Filtering
                                (FinanceFilterTarget tab row)
                                (editorText FilterField (Just 1) (financeQuery t))
                        , notice = Nothing
                        }
            FinanceApprove -> case drop row (financeRows screen) of
                r : _
                    | Just ref <- financeRef r ->
                        put t {mode = Confirming ref (ViewingFinance tab row), notice = Nothing}
                _ -> pure ()
            FinanceExplain -> traverse_ (explain t) (listToMaybe (drop row (financeRows screen)) >>= financeSubject)
            FinanceOpenMaster -> put (openMaster t)
            FinanceOpenManagement -> put (openManagement t)
            FinanceOpenExport -> put (openExport t)
            FinanceHelp -> put t {helpOpen = True}
            FinanceClose -> put t {mode = Browsing, notice = Nothing}
            FinanceQuit -> halt
            where
                screen = finance t tab
                count = length (financeRows screen)
        viewingManagement t tab row selection key =
            void $ dispatch (managementKeys (language t)) key [] \case
                ManagementNextTab -> put t {mode = ViewingManagement (nextManagementTab tab) 0 selection}
                ManagementPreviousTab ->
                    put t {mode = ViewingManagement (previousManagementTab tab) 0 selection}
                ManagementNext -> put t {mode = ViewingManagement tab (moveSelection count 1 row) selection}
                ManagementPrevious ->
                    put t {mode = ViewingManagement tab (moveSelection count (-1) row) selection}
                ManagementPageNext ->
                    put t {mode = ViewingManagement tab (moveSelection count 10 row) selection}
                ManagementPagePrevious ->
                    put t {mode = ViewingManagement tab (moveSelection count (-10) row) selection}
                ManagementPeriodNext -> reselect selection {selPeriod = cycleSelection optionsPeriods (selPeriod selection) 1}
                ManagementPeriodPrevious ->
                    reselect selection {selPeriod = cycleSelection optionsPeriods (selPeriod selection) (-1)}
                ManagementAccountNext ->
                    reselect selection {selAccount = cycleSelection optionsAccounts (selAccount selection) 1}
                ManagementAccountPrevious ->
                    reselect selection {selAccount = cycleSelection optionsAccounts (selAccount selection) (-1)}
                ManagementDepartmentNext ->
                    reselect selection {selDepartment = cycleSelection optionsDepartments (selDepartment selection) 1}
                ManagementDepartmentPrevious ->
                    reselect
                        selection {selDepartment = cycleSelection optionsDepartments (selDepartment selection) (-1)}
                ManagementEditionNext ->
                    reselect selection {selEdition = cycleSelection editionOptions (selEdition selection) 1}
                ManagementBudgetNext ->
                    reselect
                        selection {
                            selBudget = cycleSelection budgetOptions (selBudget selection) 1
                            , selEdition = Nothing
                            }
                ManagementMakeDraft -> case tab of
                    RecurringTab' ->
                        traverse_
                            (draftSelected . rovOccurrence)
                            (listToMaybe (drop row (managementOccurrences (today t) (bookState t))))
                    ReversalTab' ->
                        traverse_
                            (draftTakedown . rpvEntry)
                            (listToMaybe (drop row (managementReversals (today t) (bookState t))))
                    _ -> pure ()
                ManagementOpenMaster -> put (openMaster t)
                ManagementHelp -> put t {helpOpen = True}
                ManagementClose -> put t {mode = ViewingFinance ManagementTab 0, notice = Nothing}
                ManagementQuit -> halt
            where
                screen = management t tab selection
                count = length (msRows screen)
                options = managementOptions (today t) (bookState t)
                optionsPeriods = moPeriods options
                optionsAccounts = map fst (moAccounts options)
                optionsDepartments = map fst (moDepartments options)
                budgets = findAllBudgets (bookManagement (bookState t))
                budgetOptions = map budgetId budgets
                editionOptions = case chosenBudget of
                    budget : _ -> [0 .. length (editionsOf budget) - 1]
                    [] -> []
                chosenBudget = case selBudget selection of
                    Just budget -> [b | b <- budgets, budgetId b == budget]
                    Nothing -> take 1 (reverse budgets)
                editionsOf budget = case budgetEditions budget of
                    first :| rest -> first : rest
                reselect next = put t {mode = ViewingManagement tab 0 next, notice = Nothing}
                -- 作るのは下書きだけで、確定は仕訳の画面で行う
                draftSelected occurrence =
                    let
                        shownId = displayRecurringIn (bookManagement (bookState t)) (occurrenceRecurring occurrence)
                        request = DraftOccurrenceRequest shownId (occurrenceDay occurrence) []
                        made = showDraftMade (language t) (T.show (occurrenceDay occurrence)) . responseOccurrenceEntry
                    in
                        drafting (\env s -> fmap made <$> draftOccurrence env s request)
                draftTakedown original =
                    let
                        shownId = displayEntryIn (bookLedger (bookState t)) (entryId original)
                        made x = sayDraftMade (language t) (responseReversalEntry x) shownId
                    in
                        drafting (\env s -> fmap made <$> draftReversal env s (DraftReversalRequest shownId))
                drafting useCase = transit t RecordingTransaction do
                    result <- runUseCase (openedBook t) useCase
                    pure \current -> case result of
                        Right (next, said) ->
                            current {openedBook = next, notice = Just (Notice Succeeded [said])}
                        Left err ->
                            current {
                                notice =
                                    Just (presentFailure (language current) (labelsFor (bookState current)) err)
                                }
        exporting t state editor key mods
            -- 保存場所の行では文字入力を優先する（移動・確定・取消だけ操作として扱う）
            | wzRow state == 2
            , key `notElem` [Vty.KUp, Vty.KDown, Vty.KEnter, Vty.KEsc] = do
                editor' <- nestEventM' editor (handleEditorEvent (VtyEvent (Vty.EvKey key mods)))
                put t {mode = Exporting state editor'}
            | otherwise =
                void $ dispatch (wizardKeys (language t)) key [] \case
                    WizardPrevious -> put t {mode = Exporting (moveWizardRow (-1) state) editor}
                    WizardNext -> put t {mode = Exporting (moveWizardRow 1 state) editor}
                    WizardValuePrevious -> changeValue (-1)
                    WizardValueNext -> changeValue 1
                    WizardConfirm
                        | wzRow state == 3 -> writeWizard t state editor
                        | otherwise -> put t {mode = Exporting (moveWizardRow 1 state) editor}
                    WizardOpenMaster -> put (openMaster t)
                    WizardHelp -> put t {helpOpen = True}
                    WizardClose -> put t {mode = Browsing, notice = Nothing}
                    WizardQuit -> halt
            where
                changeValue delta = case wzRow state of
                    0 ->
                        let
                            state' = cyclePurpose delta state
                            destination =
                                takeDirectory (openedRoot (openedBook t))
                                    </> T.unpack
                                        (defaultDestinationName (fromEnum (wzPurpose state')))
                        in
                            put
                                t {
                                    mode =
                                        Exporting
                                            state'
                                            (editorText FilterField (Just 1) (T.pack destination))
                                    }
                    1 -> put t {mode = Exporting (cyclePeriod delta state) editor}
                    _ -> pure ()
        writeWizard t state editor = case wzDocument screen of
            Nothing ->
                put
                    t {
                        notice =
                            Just
                                ( Notice
                                    Failed
                                    [wizardText (language t) (WriteFailed (wzPreviewTitle screen))]
                                )
                        }
            Just document -> do
                result <-
                    liftIO
                        ( writeExport
                            (openedRoot (openedBook t))
                            destination
                            (renderExport (presentExportWarnings (language t) document) document)
                        )
                case result of
                    Right () ->
                        put
                            t {
                                mode = Browsing
                                , notice =
                                    Just
                                        ( Notice
                                            Succeeded
                                            [ wizardText
                                                (language t)
                                                ( maybe
                                                    (WroteFile (T.pack destination))
                                                    (WriteSucceeded (T.pack destination))
                                                    (documentRows document)
                                                )
                                            ]
                                        )
                                }
                    Left err ->
                        put
                            t {
                                notice =
                                    Just
                                        ( Notice
                                            Failed
                                            [presentExportFileError (language t) err]
                                        )
                                }
            where
                screen = wizard t state editor
                destination = T.unpack (T.strip (T.concat (getEditContents editor)))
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
                edited <- nestEventM' editor (handleEditorEvent event)
                put t {mode = Filtering target edited}
        confirming t ref back key = case key of
            Vty.KEsc -> put t {mode = back, notice = Nothing}
            Vty.KEnter -> transit t RecordingTransaction do
                result <-
                    runUseCase (openedBook t) (\env s -> postJournal env s (PostJournalRequest ref []))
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
        -- 関係は Tx の履歴から作るので時間がかかりうる。遷移として待つ
        explain t subject = transitWith t TracingGrounds do
            let
                projected = projectTrace (openedTxHistory (openedBook t))
            _ <- evaluate projected
            pure . (,Nothing) $ \current -> case projected of
                Right projection ->
                    current {mode = Explaining projection (startTrail subject) (mode current), notice = Nothing}
                Left e ->
                    current {notice = Just (Notice Failed [presentTraceError (language current) (bookState current) e])}
        explaining t projection trail back key = void $ dispatch (explainKeys (language t)) key [] \case
            ExplainPrevious -> move (-1)
            ExplainNext -> move 1
            ExplainPagePrevious -> move (-10)
            ExplainPageNext -> move 10
            ExplainFollow -> put t {mode = Explaining projection (followTrail lines' trail) back}
            ExplainBack -> put t {mode = maybe back (\previous -> Explaining projection previous back) (backTrail trail)}
            ExplainHelp -> put t {helpOpen = True}
            ExplainQuit -> halt
            where
                lines' = explained t projection trail
                move step = put t {mode = Explaining projection (moveTrail step lines' trail) back}
        -- 予定は Tx の履歴（記録した Tx の対応付け）から作るので、遷移として待つ
        openSchedule t contract = transitWith t DerivingSchedule do
            let
                found =
                    [ view
                    | view <- scheduleViews (today t) Nothing (openedTxHistory (openedBook t)) (bookState t)
                    , contractId (viewContract view) == contractId contract
                    ]
            _ <- evaluate (length (foldMap (either (const []) id . viewLines) found))
            pure . (,Nothing) $ \current -> case found of
                view : _ ->
                    current {
                        mode =
                            Scheduling
                                (startTimeline (timelineRows (language current) (bookState current) (txIds current) view) view)
                                (mode current)
                        , notice = Nothing
                        }
                [] ->
                    current {
                        notice =
                            Just (Notice Failed [sayNoTerms (language current) (contractTitle (contractContent contract))])
                        }
        scheduling t timeline back key = void $ dispatch (timelineKeys (language t)) key [] \case
            TimelinePrevious -> move (-1)
            TimelineNext -> move 1
            TimelinePagePrevious -> move (-10)
            TimelinePageNext -> move 10
            TimelineFold -> put t {mode = Scheduling (foldTimeline shownRows timeline) back}
            TimelineNextDue -> put t {mode = Scheduling (seekNextDue rowsOf timeline) back}
            TimelineRecord -> case take 1 (drop (timelineSelected timeline) shownRows) >>= foldMap pure . tlRecordedIn of
                [] -> put t {mode = Scheduling (showRecord [sayNoRecord lang] timeline) back}
                tx : _ -> transitWith t TracingGrounds do
                    let
                        shownRecord = recordedLines lang (timeZone t) (openedBook t) tx
                    _ <- evaluate (sum (map T.length shownRecord))
                    pure (\current -> current {mode = Scheduling (showRecord shownRecord timeline) back}, Nothing)
            TimelineEntry -> case take 1 (drop (timelineSelected timeline) shownRows) >>= foldMap pure . tlEntry of
                [] -> put t {notice = Just (Notice Failed [sayNoEntryMatched lang])}
                entry : _ -> explain t (RecordSubject (EntityNode (RefJournal entry)))
            TimelineHelp -> put t {helpOpen = True}
            TimelineBack -> put t {mode = back, notice = Nothing}
            TimelineQuit -> halt
            where
                lang = language t
                rowsOf = timelineRows lang (bookState t) (txIds t) (timelineSchedule timeline)
                shownRows = rowsOf (timelineOpened timeline)
                move step = put t {mode = Scheduling (moveTimeline step shownRows timeline) back}
        exploring t editor header hits chosen key mods = do
            handled <- dispatch (exploreKeys lang) key mods \case
                CloseExplore -> put t {mode = Browsing, notice = Nothing}
                NextCandidate ->
                    put t {mode = Exploring editor header hits (moveSelection (length hits) 1 chosen)}
                PreviousCandidate ->
                    put t {mode = Exploring editor header hits (moveSelection (length hits) (-1) chosen)}
                OpenCandidate -> case drop chosen hits of
                    hit : _ -> case hitViewTarget hit of
                        JournalTarget ref ->
                            put
                                t {
                                    journalQuery = mempty
                                    , selected =
                                        fromMaybe 0 (findIndex ((== ref) . rowRef) (rows t {journalQuery = mempty}))
                                    , mode = Browsing
                                    , notice = Nothing
                                    }
                        EvidenceTarget ref ->
                            put
                                t {
                                    financeQuery = ref
                                    , mode = ViewingFinance EvidenceCheckTab 0
                                    , notice = Nothing
                                    }
                    [] -> pure ()
                RunSearch -> case (mkExploreQuery (T.concat (getEditContents editor)) defaultExploreLimit, explorer t) of
                    (Left err, _) -> put t {notice = Just (Notice Failed [presentQueryError lang err])}
                    (_, Left said) -> put t {notice = Just said}
                    (Right query, Right (documents, ask)) -> transitWith t Searching do
                        answer <- measure (openedTiming (openedBook t)) Querying (ask query)
                        (,either (const Nothing) (Just . length) answer) <$> pure \current -> case (mode current, answer) of
                            (Exploring e _ _ _, Right candidates) ->
                                let
                                    view = matchCandidates documents candidates
                                in
                                    current {
                                        mode =
                                            Exploring
                                                e
                                                (presentExploreHeader lang Reflecting view)
                                                (presentExploreHits lang (bookState current) view)
                                                0
                                        , notice = Nothing
                                        }
                            (_, Left why) -> current {notice = Just (Notice Failed (presentUnavailable lang why))}
                            _ -> current
            unless handled do
                edited <- nestEventM' editor (handleEditorEvent event)
                put t {mode = Exploring edited header hits chosen}
            where
                lang = language t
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
        confirmingForm
            :: Ord f
            => Tui
            -> FormKind f
            -> Back
            -> FocusRing Name
            -> [(f, Editor Text Name)]
            -> Vty.Key
            -> EventM Name Tui ()
        confirmingForm t kind back ring fields = \case
            Vty.KEsc -> put t {mode = Filling kind back ring fields Nothing, notice = Nothing}
            Vty.KEnter -> submitForm t kind back ring fields
            _ -> pure ()
        submitForm
            :: Ord f
            => Tui
            -> FormKind f
            -> Back
            -> FocusRing Name
            -> [(f, Editor Text Name)]
            -> EventM Name Tui ()
        submitForm t kind back ring fields =
            transit t (formActivity kind) do
                (next, said) <- submit (language t) (openedBook t) kind form
                traverse_ (reindex t) next
                pure \current -> case next of
                    Just s ->
                        current {
                            openedBook = s
                            , mode = backMode back
                            , notice = Just said
                            , pulse = checked (clock current) s (pulse current)
                            }
                    Nothing ->
                        current {
                            mode = Filling kind back ring fields Nothing
                            , notice = Just said
                            }
            where
                form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]
        fillForm
            :: Ord f
            => Tui
            -> FormKind f
            -> Back
            -> FocusRing Name
            -> [(f, Editor Text Name)]
            -> Maybe Picking
            -> Vty.Key
            -> [Vty.Modifier]
            -> EventM Name Tui ()
        fillForm t kind back ring fields picking key mods = case (context, picking) of
            -- 一覧から選んでいる：↑↓ で選び、Enter で欄に入れ、Esc で閉じる
            (Just (i, l, typed), Just p) -> do
                let
                    (items, index, again) = case p of
                        Suggesting n -> (suggestions t l typed, n, Suggesting)
                        Consulting n -> (lookupItems (consulted t l), n, Consulting)
                    pickAt q = put t {mode = Filling kind back ring fields q}
                    acceptWith ring' = case drop index items of
                        item : _ ->
                            put t {mode = Filling kind back ring' (fillIn i (itemValue item) fields) Nothing}
                        [] -> pickAt Nothing
                handled <- dispatch (lookupKeys (language t)) key mods \case
                    PickPrevious -> pickAt (Just (again (moveSelection (length items) (-1) index)))
                    PickNext -> pickAt (Just (again (moveSelection (length items) 1 index)))
                    PickAccept -> acceptWith ring
                    PickAcceptNext -> acceptWith (focusNext ring)
                    PickAcceptPrevious -> acceptWith (focusPrev ring)
                    PickClose -> pickAt Nothing
                -- 候補を選ぶ途中で文字を打てば、候補から欄に戻ってそのまま入力する（重ねたマスタでは受けない）
                unless handled case p of
                    Suggesting _ -> edit t kind back ring fields
                    Consulting _ -> pure ()
            _ -> do
                handled <- dispatch (formKeys (language t) (isJust context)) key mods \case
                    CancelForm
                        | hasBook t -> put t {mode = backMode back, notice = Nothing}
                        | otherwise -> halt
                    NextField -> put t {mode = Filling kind back (focusNext ring) fields Nothing}
                    PreviousField -> put t {mode = Filling kind back (focusPrev ring) fields Nothing}
                    -- 鍵のない帳簿のフォルダなら、先に復旧コードを示して確かめる（9.8.5）
                    SubmitForm
                        | BookForm <- kind
                        , isNothing (openedRepository (openedBook t))
                        , Right _ <- bookUseCase form -> do
                            code <- liftIO newRecoveryCode
                            check <- liftIO (chooseRecoveryCheck code)
                            put t {mode = fillOut (RecoveryForm code check form) back recoveryFields, notice = Nothing}
                        | TransactionForm <- kind -> case transactionRequest form of
                            Right request ->
                                put
                                    t {
                                        mode =
                                            ConfirmingForm
                                                kind
                                                back
                                                ring
                                                fields
                                                (presentTransactionConfirmation (language t) request)
                                        , notice = Nothing
                                        }
                            Left errors ->
                                put
                                    t {
                                        notice =
                                            Just
                                                ( presentFieldErrors
                                                    (language t)
                                                    (fieldLabel (language t) TransactionForm)
                                                    errors
                                                )
                                        }
                        | otherwise -> submitForm t kind back ring fields
                    ChooseSuggestion -> case context of
                        Just (_, l, typed)
                            | not (null (suggestions t l typed)) ->
                                put t {mode = Filling kind back ring fields (Just (Suggesting 0))}
                        _ -> pure ()
                    -- 打った文字から始まる最初の項目を選んだ状態で開く
                    BrowseMaster -> case context of
                        Just (_, l, typed) ->
                            let
                                start = fromMaybe 0 (findIndex ((typed `T.isPrefixOf`) . itemValue) (lookupItems (consulted t l)))
                            in
                                put t {mode = Filling kind back ring fields (Just (Consulting start))}
                        Nothing -> pure ()
                -- 操作のキーでなければ、選んだ入力欄への入力
                unless handled (edit t kind back ring fields)
            where
                context = lookupContext kind ring fields
                form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]
        edit
            :: Ord f
            => Tui -> FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> EventM Name Tui ()
        edit t kind back ring fields = do
            edited <- traverse (editFocused (focusGetCurrent ring)) (zip [0 ..] fields)
            put t {mode = Filling kind back ring edited Nothing}
        -- 編集中の設定は保存せずに捨ててマスタ画面を開く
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
        editFocused :: Maybe Name -> (Int, (f, Editor Text Name)) -> EventM Name Tui (f, Editor Text Name)
        editFocused current (i, (field, editor))
            | current == Just (FieldName i) = (field,) <$> nestEventM' editor (handleEditorEvent event)
            | otherwise = pure (field, editor)


-- | この帳簿の、停止していない利用者（Actor ID と表示名）。
actorNames :: Tui -> [(Text, Text)]
actorNames t =
    [ (identifier (actorViewId actor), actorViewName actor)
    | actor <- actorViews (bookState t)
    , actorViewActive actor
    ]


identifier :: Id k -> Text
identifier (Id uuid) = UUID.toText uuid


{- | この端末の既定の利用者。決まっていなければ、パスキーを持つ利用者が一人だけのときその人。
パスキーがなければサインインできないので 'Nothing'。
-}
usualSigner :: Tui -> Maybe ActorView
usualSigner t = case filter chosen holders of
    [only] -> Just only
    _ -> Nothing
    where
        holders =
            [ actor
            | actor <- actorViews (bookState t)
            , actorViewActive actor
            , any credentialViewActive (actorViewCredentials actor)
            ]
        chosen actor = maybe True (== identifier (actorViewId actor)) (prefDefaultActor (prefs t))


-- | 画面を開いたとき：設定で求めていて、まだサインインしていなければ、サインインの画面を重ねる（Esc で飛ばせる）。
startSignIn :: EventM Name Tui ()
startSignIn = do
    t <- get
    when
        ( prefSignInAtStart (prefs t)
            && isJust (prefDefaultActor (prefs t))
            && isJust (usualSigner t)
            && isNothing (signedInUntil t)
        )
        (signInHere t)


signInHere :: Tui -> EventM Name Tui ()
signInHere t = case usualSigner t of
    Nothing -> put t {notice = Just (Notice Failed [phoneText (language t) SayNoDefault])}
    Just actor -> transit t SigningIn do
        result <-
            beginSession
                ( \organization digest candidates ->
                    atPhone (events t) (phoneStop t) (AskSignIn (actorViewName actor)) \options ->
                        phoneSignIn options organization digest candidates
                )
                (sessionLength (prefs t))
                (openedBook t)
                (actorViewId actor)
        pure \current -> case result of
            Left failure -> current {notice = Just (outcomeNotice (presentActorFailure (language current) failure))}
            Right (next, local) ->
                current {
                    openedBook = next
                    , signedInUntil = Just (localSessionExpiresAt local)
                    , notice =
                        Just
                            ( Notice
                                Succeeded
                                [ phoneText
                                    (language current)
                                    (SaySignedIn (localClock (timeZone current) (localSessionExpiresAt local)) (actorViewName actor))
                                ]
                            )
                    }


signOutHere :: Tui -> EventM Name Tui ()
signOutHere t = transit t SigningOut do
    result <- endSession (openedBook t)
    pure \current -> case result of
        Left failure -> current {notice = Just (outcomeNotice (presentActorFailure (language current) failure))}
        Right Nothing -> current {notice = Just (Notice Failed [phoneText (language current) SayNotSignedIn])}
        Right (Just next) ->
            current {
                openedBook = next
                , signedInUntil = Nothing
                , notice = Just (Notice Succeeded [phoneText (language current) SaySignedOut])
                }


sessionExpired :: UTCTime -> Tui -> Bool
sessionExpired now t = isNothing (pending t) && maybe False (<= now) (signedInUntil t)


-- | 期限の過ぎたサインインを、本人確認なしの登録した利用者に戻す（サインインが続いているように見せない）。
expire :: Tui -> Tui
expire t =
    t {
        openedBook = book {openedActor = lowered}
        , signedInUntil = Nothing
        , notice = Just (Notice Failed [phoneText (language t) SayExpired])
        }
    where
        book = openedBook t
        lowered = case openedActor book of
            User (SignedIn actor _) -> User (Registered actor)
            other -> other


{- | スマートフォンでの確認の間、画面に QR と進み具合を重ねる。@stop@ の合図でやめる。
待つのは遷移のスレッドで、画面は止まらない。
-}
atPhone
    :: BChan TuiEvent
    -> MVar ()
    -> PhoneAsk
    -> (Options -> IO (Either PasskeyFailure a))
    -> IO (Either PasskeyFailure a)
atPhone channel stop asked ceremony = do
    _ <- tryTakeMVar stop
    writeBChan channel (PhoneAsked asked)
    cancellable (takeMVar stop) (ceremony (phoneOptions (writeBChan channel . PhoneStepped)))
        `finally` writeBChan channel PhoneClosed


-- | 承認が要る操作で、同じ画面を重ねて承認を求める（6.25.5）。
approvingAtPhone :: BChan TuiEvent -> MVar () -> Maybe ActorId -> Presence
approvingAtPhone channel stop actor =
    Presence actor False \request ->
        atPhone channel stop (AskApproval (requestEvents request)) \options ->
            presenceConfirm (phonePresence options (const (pure ())) actor False) request


{- | 探索検索の問い合わせの口と、索引にした射影。索引が今の帳簿の射影を反映していなければ使わず、
準備の進み具合か使えない理由を返す（古い索引の結果を今の結果として見せない、FR-SRH-006・013）。
-}
explorer :: Tui -> Either Notice ([SearchDocument], Asker)
explorer t = case finder t of
    Prepared indexed ask
        | indexed == current -> Right (indexed, ask)
        | otherwise -> Left (presentNotReady lang 0 (length current))
    Preparing indexed total -> Left (presentNotReady lang indexed total)
    Unprepared why -> Left (Notice Failed (presentUnavailable lang why))
    where
        lang = language t
        current = projectDocuments (bookState t)


-- | 帳簿が変わって射影も変わったら、索引を作り直させる（FR-SRH-013）。
reindex :: Tui -> OpenBook -> IO ()
reindex t s =
    unless (projected == projectDocuments (bookState t)) do
        _ <- tryTakeMVar (projections t)
        putMVar (projections t) projected
    where
        projected = projectDocuments (openedState s)


{- | 探索検索の索引を、渡された射影ごとに作り直し続ける（FR-SRH-013）。準備の進み具合・準備完了・失敗を
画面に知らせ、準備ができたら次の射影が届くまで問い合わせの口を開けておく。失敗しても記帳は止めない（FR-SRH-007）。
-}
indexing :: Indexer -> BChan TuiEvent -> MVar [SearchDocument] -> IO ()
indexing indexer events projections' = forever do
    documents <- takeMVar projections'
    let
        total = length documents
        -- 進み具合は詰まれば捨てる（表示だけ）。準備完了と失敗は捨てない
        progress n = void (writeBChanNonBlocking events (Indexing n total))
        serve ask = writeBChan events (Explorable documents ask) >> void (readMVar projections')
    writeBChan events (Indexing 0 total)
    result <- tryJust synchronous (indexer documents progress serve)
    case result of
        Right (Right ()) -> pure ()
        Right (Left why) -> writeBChan events (Unexplorable why)
        Left _ -> writeBChan events (Unexplorable SearchStopped)


synchronous :: SomeException -> Maybe SomeException
synchronous e = maybe (Just e) (const Nothing) (fromException @SomeAsyncException e)


{- | 遷移を待つ間の処理を測り、完了の行の値を添えて返す（設計書 11.7.3）。
同期の例外は 'Left' にし（画面が安全に止める）、非同期の例外は握り潰さずに投げ直す。
内訳は帳簿の受け皿 @sink@ から取り出す（取り出すと空になる）。
-}
transitResult
    :: NFData a => TimingSink -> Activity -> IO (a, Maybe Int) -> IO (Either SomeException (a, Completion))
transitResult sink activity work =
    tryJust synchronous do
        ((value, count), took) <- timed work
        stages <- drainTimings sink
        now <- getCurrentTime
        pure (value, Completion activity count took stages now)


-- | 画面のキーの一覧で振り分ける。受け付けたキーなら 'True'（衝突はテストで防ぎ、ここでは受け付けない）。
dispatch
    :: (Bounded k, Enum k, Ord k, Show k)
    => ScreenKeys k -> Vty.Key -> [Vty.Modifier] -> (k -> EventM Name Tui ()) -> EventM Name Tui Bool
dispatch keys key mods act = either (const (pure False)) (\d -> handleKey d key mods) (screenDispatcher keys act)


{- | IO の要る画面の遷移：@work@ を別のスレッドで実行し、終わるまで右下に処理中の行を出す（設計書 11.7.1）。
@work@ は遷移を、終わった時点の画面の状態に当てる関数で返す。待つ間に届いた通信の表示を失わないため。
IO の要らない遷移はその場で行う。
-}
transit :: Tui -> Activity -> IO (Tui -> Tui) -> EventM Name Tui ()
transit t activity work = transitWith t activity ((,Nothing) <$> work)


{- | 'transit' に照会の件数を添える。@work@ を測り（設計書 11.7.3）、終わったら完了の行を出す。
測るのは @work@ の IO（読込・ユースケース・保存・照会の問い合わせ）と、返した件数の評価までで、
画面の状態に当てる関数の中の表示用の値の組み立ては、描くときに行われる。
-}
transitWith :: Tui -> Activity -> IO (Tui -> Tui, Maybe Int) -> EventM Name Tui ()
transitWith t activity work = do
    started <- liftIO getCurrentTime
    -- 開き直しても受け皿は同じなので、遷移の前の帳簿から取り出せる
    _ <-
        liftIO
            ( forkIO
                ( transitResult (openedTiming (openedBook t)) activity work
                    >>= writeBChan (events t) . either Crashed (Finished . finish)
                )
            )
    put t {pending = Just (activity, started)}
    where
        finish (apply, done) current = (apply current) {completed = Just done}


{- | 右下の通信の表示に流すもの（設計書 11.7.1）。何を流すか（hushway・偽の通信・なし）は起動する側が決め、
画面は hushway を知らない。@feedRun@ は届いた出来事と停止の理由を渡し続け、画面を閉じると止められる。
-}

-- | 正本の確認を、通信の出来事と同じ右下の欄に流す。
checked :: UTCTime -> OpenBook -> NetworkPulseView -> NetworkPulseView
checked now s v = foldl' (\w c -> observe now (Checked c) w) v (openedChecks s)


data NetworkFeed = NetworkFeed {
    feedSource :: Source
    , feedRun :: (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
    }


-- | 使い方を、利用者が選んだ言語で標準出力に示す（@owl --help@）。
showUsage :: IO ()
showUsage = do
    lang <- loadLanguage
    putStrLn (T.unpack (usageText lang))


-- | 起動の引数の誤りを、利用者が選んだ言語で示して終わる（使い方を尋ねただけなら成功とする）。
failLaunch :: LaunchError -> IO a
failLaunch e = do
    lang <- loadLanguage
    case e of
        Misused HelpAsked _ -> putStrLn (T.unpack (launchErrorText lang e)) *> exitSuccess
        _ -> do
            traverse_ (hPutStrLn stderr . T.unpack) [launchErrorText lang e, helpHintText lang]
            exitWith (ExitFailure 2)


-- | この端末の ID を使えないことを示して終わる（終了コード 4：環境の失敗）。
failDevice :: FilePath -> IO a
failDevice path = do
    lang <- loadLanguage
    hPutStrLn stderr (T.unpack (deviceUnusableText lang path))
    exitWith (ExitFailure 4)


{- | 帳簿のフォルダ @root@ を、この端末（@peer@、鍵の置き場 @keys@）として開く。
探索検索の索引は @indexer@ で、開いた帳簿の射影から裏で作り始める（FR-SRH-013）。
-}
runTui :: NetworkFeed -> Indexer -> KeyStore -> UUID -> FilePath -> IO ()
runTui feed indexer keys peer root = do
    name <- declaredName
    zoned <- getZonedTime
    opened <- openBook keys peer (declaredUser name) root
    now <- getCurrentTime
    stop <- newEmptyMVar
    file <- preferencesFile
    (chosen, loaded) <- loadChosenPreferences
    let
        day = localDay (zonedTimeToLocalTime zoned)
        warning = either (Just . presentPreferencesError (prefLanguage chosen)) (const Nothing) loaded
    case opened of
        Left e -> failWith (noticeLines (presentFailure (prefLanguage chosen) plainLabels (NotSaved e)))
        Right blank -> do
            events <- newBChan 64
            (claim, local) <- currentClaim blank Nothing (prefDefaultActor chosen >>= parseId)
            let
                s =
                    blank {
                        openedActor = claim
                        , openedPresence = Just (approvingAtPhone events stop (claimedActor claim))
                        }
            void (forkIO (ticking events))
            let
                documents = projectDocuments (openedState s)
            projections' <- newMVar documents
            -- 出来事は詰まれば捨てる（表示だけ）。停止の理由は捨てない
            let
                network = feedRun feed (void . writeBChanNonBlocking events . Heard) (writeBChan events . Lost)
            -- 索引の準備のスレッドは、閉じるときに止まるのを待たない。shittaka の答えを待つ読み込みは
            -- 中断できないため。owl が終われば口が閉じ、shittaka は索引を消して終わる
            (closed, vty) <- bracket (forkIO network) killThread \_ ->
                bracket (forkIO (indexing indexer events projections')) (void . forkIO . killThread) \_ ->
                    customMainWithDefaultVty
                        (Just events)
                        app
                        ( Tui
                            s
                            ( if isNothing (bookIdentity (openedState s))
                                then fillOut BookForm ToJournal (bookFields day)
                                else Browsing
                            )
                            0
                            warning
                            day
                            (checked now s emptyPulse)
                            (feedSource feed)
                            now
                            0
                            chosen
                            file
                            Nothing
                            Nothing
                            False
                            events
                            (Preparing 0 (length documents))
                            mempty
                            mempty
                            projections'
                            Nothing
                            stop
                            (localSessionExpiresAt <$> local)
                            (zonedTimeZone zoned)
                        )
            Vty.shutdown vty
            when (prefSignOutAtExit (prefs closed) && isJust (signedInUntil closed)) do
                ended <- endSession (openedBook closed)
                traverse_
                    (hPutStrLn stderr . T.unpack)
                    (either (noticeLines . outcomeNotice . presentActorFailure (language closed)) (const []) ended)
    where
        ticking :: BChan TuiEvent -> IO ()
        ticking events = forever (writeBChan events Tick >> threadDelay 120000)
        failWith ls = traverse_ (hPutStrLn stderr . T.unpack) ls >> exitFailure
