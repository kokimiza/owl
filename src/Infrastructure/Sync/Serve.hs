{- | 同期のプロセスの本体（@owl serve@、設計書 9.9.1）。

hushway を監督し、自端末の Manifest の更新を告知し、様子を 'Infrastructure.Sync.Control' の状態に書く。
停止の要求・Ctrl+C で終わる。hushway を起動し直しても動かなければ、理由を状態に残して終わる。
記帳はこのプロセスに依存しない。
-}
module Infrastructure.Sync.Serve
    ( serveBook
    )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (AsyncException (UserInterrupt), bracket, handleJust)
import Control.Monad (guard, join)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Time.Clock (UTCTime, getCurrentTime)

import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine
    ( Engine
    , EngineConfig (..)
    , EngineEvents (..)
    , SyncHandler (syncNotices)
    , givenUp
    , watchBook
    , withEngine
    )
import Infrastructure.Sync.Control
import Query.NetworkPulse (NetworkPulseView, emptyPulse, loseEngine, observe)
import Query.SyncView (SyncView (..), syncView)


-- | 停止を求められるまで動く。@heard@ には、状態が変わるたびに新しい状態を渡す。
serveBook
    :: KeyStore -> FilePath -> EngineConfig -> (SyncView -> IO ()) -> IO (Either SyncFailure ())
serveBook keys root config heard =
    fmap join . whileServing root . interruptible $ do
        started <- getCurrentTime
        pulse <- newIORef emptyPulse
        let
            change f = atomicModifyIORef' pulse \p -> (f p, ())
            events =
                EngineEvents
                    (\telemetry -> getCurrentTime >>= \now -> change (observe now telemetry))
                    (change . loseEngine)
        withEngine config events \engine ->
            bracket (forkIO (watchBook keys 2000000 root config engine)) killThread \_ ->
                monitor root heard started pulse config engine
    where
        -- Ctrl+C は利用者による停止で、異常終了ではない
        interruptible = handleJust (guard . (== UserInterrupt)) \() -> Right () <$ clearSyncStatus root


-- | 0.2 秒ごとに、変わった状態を書き、終わる理由がないかを確かめる。
monitor
    :: FilePath
    -> (SyncView -> IO ())
    -> UTCTime
    -> IORef NetworkPulseView
    -> EngineConfig
    -> Engine
    -> IO (Either SyncFailure ())
monitor root heard started pulse config engine = go Nothing Nothing
    where
        -- 最後に知らせた状態と、書けたことを確かめた最後の状態（書けなければ次の機会に書く）
        go told written = do
            -- 諦めたかを先に見る：その後に読む状態は、諦めた理由を含む
            gaveUp <- givenUp engine
            now <- getCurrentTime
            notices <- syncNotices (engineSync config)
            current <- syncView started now notices <$> readIORef pulse
            told' <- if told `matches` current then pure told else Just current <$ heard current
            written' <- if written `matches` current then pure written else record current
            stop <- stopRequested root
            case gaveUp of
                _ | stop -> Right () <$ clearSyncStatus root
                Just reason -> pure (Left (EngineGaveUp reason))
                Nothing -> threadDelay 200000 >> go told' written'
        record current = do
            saved <- saveSyncStatus root current
            pure (if saved then Just current else Nothing)
        matches previous current = fmap shown previous == Just (shown current)
        shown v = (syncLink v, syncAddress v, syncPeers v, syncExchangeNotices v)
