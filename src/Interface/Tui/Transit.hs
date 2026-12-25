-- | 時間のかかる操作の進め方（処理中の表示・キーの割り当て・失敗）
module Interface.Tui.Transit
    ( synchronous
    , transitResult
    , dispatch
    , transit
    , transitWith
    , checked
    )
where

import Brick.BChan (writeBChan)
import Brick.Keybindings (handleKey)
import Brick.Types (EventM)
import Control.Concurrent (forkIO)
import Control.DeepSeq (NFData)
import Control.Exception (SomeAsyncException, SomeException, fromException, tryJust)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (put)
import Data.Time.Clock (UTCTime, getCurrentTime)

import Graphics.Vty qualified as Vty

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Controller.Keys (ScreenKeys, screenDispatcher)
import Interface.Presenter.Activity (Completion (..))
import Interface.Tui.State
import Interface.View.Name (Name (..))
import Query.NetworkPulse (NetworkPulseView, Telemetry (Checked), observe)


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


-- | 正本の確認を、通信の出来事と同じ右下の欄に流す。
checked :: UTCTime -> OpenBook -> NetworkPulseView -> NetworkPulseView
checked now s v = foldl' (\w c -> observe now (Checked c) w) v (openedChecks s)
