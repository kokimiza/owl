-- | 画面の状態と、起きる出来事
module Interface.Tui.State
    ( Back (..)
    , Picking (..)
    , Mode (..)
    , FilterTarget (..)
    , Finder (..)
    , Tui (..)
    , TuiEvent (..)
    )
where

import Brick.BChan (BChan)
import Brick.Focus (FocusRing)
import Brick.Widgets.Edit (Editor)
import Control.Concurrent.MVar (MVar)
import Control.Exception (SomeException)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (TimeZone)

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Controller.Book.CreateBook (BookField)
import Interface.Controller.Contract.Timeline
import Interface.Controller.Export.Wizard (WizardState (..))
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Form (Form)
import Interface.Controller.Management.Budget (ManagementSelection (..), ManagementTab (..))
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Controller.Preferences.Settings (SettingsRow)
import Interface.Controller.Search.Explore (Asker)
import Interface.Controller.Traceability.Browse
import Interface.Forms
import Interface.Preferences (Preferences (..))
import Interface.Presenter.Activity (Completion (..))
import Interface.Presenter.Actor.Phone (PhoneAsk (..), PhoneProgress)
import Interface.Presenter.Network.Pulse (Source (..))
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Search.Explore (ExploreHitView (..))
import Interface.View.Name (Name (..))
import Query.ExploratorySearch (ExploreUnavailable (..), SearchDocument)
import Query.NetworkPulse (EngineStop, NetworkPulseView, Telemetry)
import Query.Traceability (TraceProjection)


-- | 入力欄の画面を閉じたとき（取消・送信の成功）に戻る画面。
data Back = ToJournal | ToMaster MasterTab Int


-- | 入力欄の画面で選んでいる一覧（FR-MST-007）：欄の下の候補か、重ねて開いたマスタ。選んでいる位置を持つ。
data Picking = Suggesting Int | Consulting Int


data Mode where
    Browsing :: Mode
    Filling
        :: Ord f => FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe Picking -> Mode
    -- | 復旧コードの 24 語を示す画面：語・帳簿の作成の入力・戻る画面（9.8.5）。
    ShowingRecovery :: RecoveryCode -> Form BookField -> Back -> Mode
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
