-- | 画面の状態を描く
module Interface.Tui.Draw
    ( draw
    , isMoving
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core
    ( Padding (..)
    , fill
    , padBottom
    , txt
    , vBox
    )
import Brick.Widgets.Edit (renderEditor)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, isJust)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Data.Version (showVersion)

import Data.Text qualified as T

import Infrastructure.OpenBook
import Interface.Catalog.Book.Recovery (recoveryPreface, shownRecoveryTitle)
import Interface.Catalog.Contract.Schedule (sayRecordTitle, sayTimelineHeading)
import Interface.Catalog.Header (crumbSeparator, versionLabel)
import Interface.Catalog.Keys
    ( confirmApproveText
    , confirmTitleText
    , explainKeys
    , exploreKeys
    , filterLabelText
    , helpCloseKeysText
    , helpCloseText
    , helpSections
    , helpTitleText
    , hintParts
    , lookupKeys
    , shownRecoveryKeys
    , timelineKeys
    )
import Interface.Catalog.Retro (blankChar)
import Interface.Catalog.Search.Explore (noAnswerText, queryLabelText, selectedMarkText, titleText)
import Interface.Catalog.Traceability.Explain (explainHeadingText)
import Interface.Controller.Contract.Timeline
import Interface.Controller.Export.Wizard (WizardState (..))
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Traceability.Browse
import Interface.Forms
import Interface.Preferences (Preferences (..))
import Interface.Presenter.Activity (Completion (..), presentActivity, presentCompletion)
import Interface.Presenter.Actor.Phone (presentPhone, presentSubject)
import Interface.Presenter.Contract.Timeline
    ( TimelineRow (..)
    , TimelineScreen (tlRows)
    , presentTimeline
    )
import Interface.Presenter.Export.Wizard (WizardScreen (..))
import Interface.Presenter.Finance.FinanceList (FinanceScreen (..))
import Interface.Presenter.Journal.JournalList (JournalScreen (..))
import Interface.Presenter.Management.Budget (ManagementScreen (..))
import Interface.Presenter.Master.Lookup (LookupScreen (..))
import Interface.Presenter.Master.MasterList (MasterScreen (..))
import Interface.Presenter.Network.Pulse (PulsePanel (..), isPulseMoving, presentPulse)
import Interface.Presenter.Preferences.Settings (SettingsScreen (..), presentSettings)
import Interface.Presenter.Sandbox.Banner (presentMark)
import Interface.Presenter.Search.Explore (ExploreHitView (..), presentIndexing)
import Interface.Tui.Screen
import Interface.Tui.SignIn
import Interface.Tui.State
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
import Interface.View.Notice (blankLine, drawFooter)
import Interface.View.Preferences.Settings (drawSettings)
import Interface.View.Retro (emptyState, helpOverlay, sectionHeading)
import Interface.View.Search.Explore (drawExplore)
import Interface.View.Theme (borderStyleFor)
import Interface.View.Traceability.Browse (drawBrowse)
import Paths_owl (version)
import Query.ActorView (subjectView)

import Interface.View.Retro qualified as Retro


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
            ShowingRecovery code _ _ ->
                [ vBox
                    ( [sectionHeading (borderStyleFor theme) (shownRecoveryTitle lang), blankLine]
                        <> map txt (recoveryPreface lang (recoveryWords code))
                    )
                ]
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
                                    (presentMark lang <$> openedSandboxView (openedBook t))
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
            ShowingRecovery _ _ back -> crumbs (backMode back) <> [shownRecoveryTitle lang]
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
                Nothing -> hintParts (keyHints (formKeysOf lang kind ring fields))
            ShowingRecovery {} -> hintParts (keyHints (shownRecoveryKeys lang))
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
