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
import Brick.Focus (focusRingCursor)
import Brick.Main (App (..), continueWithoutRedraw, customMainWithDefaultVty, showCursorNamed)
import Brick.Types (BrickEvent (..), EventM)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, tryPutMVar)
import Control.Exception (bracket, throwIO)
import Control.Monad (forever, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (get, put)
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime, zonedTimeZone)
import Data.UUID.Types (UUID)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Domain.Book (bookIdentity)
import Domain.Shared.Actor (claimedActor, declaredUser)
import Domain.Shared.Id (parseId)
import Infrastructure.OpenBook
import Interface.Catalog.Keys (isHelpCloseKey)
import Interface.Controller.Book.CreateBook (bookFields)
import Interface.Controller.Search.Explore (Indexer)
import Interface.Controller.Subject (declaredName)
import Interface.Forms
import Interface.Preferences (Preferences (..), loadChosenPreferences, preferencesFile)
import Interface.Presenter.Actor.Manage (presentActorFailure)
import Interface.Presenter.Actor.Phone (advancePhone, beginPhone)
import Interface.Presenter.Book.Maintenance (Outcome (outcomeNotice))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Network.Pulse (Source (..))
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Preferences.Settings (presentPreferencesError)
import Interface.Tui.Browse
import Interface.Tui.Draw
import Interface.Tui.Explain
import Interface.Tui.Explore
import Interface.Tui.Export
import Interface.Tui.Form
import Interface.Tui.Launch
import Interface.Tui.Report
import Interface.Tui.Screen
import Interface.Tui.SignIn
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Interface.View.Theme (attributes)
import Query.ExploratorySearch (projectDocuments)
import Query.NetworkPulse (EngineStop, Telemetry, emptyPulse, loseEngine, observe)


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
        (ShowingRecovery code book back, VtyEvent (Vty.EvKey key mods)) -> showRecovery t code book back key mods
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


{- | 右下の通信の表示に流すもの（設計書 11.7.1）。何を流すか（hushway・偽の通信・なし）は起動する側が決め、
画面は hushway を知らない。@feedRun@ は届いた出来事と停止の理由を渡し続け、画面を閉じると止められる。
-}
data NetworkFeed = NetworkFeed {
    feedSource :: Source
    , feedRun :: (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
    }


{- | 帳簿のフォルダ @root@ を、この端末（@peer@、鍵の置き場 @keys@）として開く。
探索検索の索引は @indexer@ で、開いた帳簿の射影から裏で作り始める（FR-SRH-013）。
-}
runTui :: NetworkFeed -> Indexer -> KeyStore -> UUID -> FilePath -> IO ()
runTui feed indexer keys peer root = do
    name <- declaredName
    zoned <- getZonedTime
    opened <- openWorkingBook keys peer (declaredUser name) root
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
