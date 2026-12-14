{- | コントローラー：同期のプロセスの起動・停止・確認（@owl sync@）と、その本体（@owl serve@）の表示。
hushway は知らない。本体の動かし方は起動の組み立て（@app/Main.hs@）から受け取る。
-}
module Interface.Controller.Sync.Service
    ( runSyncStart
    , runSyncStop
    , runSyncStatus
    , runServe
    )
where

import Data.Foldable (traverse_)
import System.Environment (getExecutablePath)
import System.IO (hFlush, stdout)

import Data.Text.IO qualified as TIO

import Infrastructure.OpenBook (SyncFailure, startSync, stopSync, syncBook, syncReport)
import Interface.Catalog.Language (Language)
import Interface.Cli (Service (..), serviceOptions)
import Interface.Presenter.Book.Maintenance (Outcome)
import Interface.Presenter.Sync.Service
import Query.SyncView (SyncView)


runSyncStart :: Language -> Service -> IO Outcome
runSyncStart lang service = do
    exe <- getExecutablePath
    presentSyncStart lang <$> startSync exe (serviceOptions service) (serviceBook service)


runSyncStop :: Language -> FilePath -> IO Outcome
runSyncStop lang book = presentSyncStop lang <$> stopSync book


runSyncStatus :: Language -> FilePath -> IO Outcome
runSyncStatus lang book =
    syncBook book >>= \case
        Left e -> pure (presentServeEnd lang (Left e))
        Right () -> presentSyncReport lang <$> syncReport book


-- | 状態が変わるたびに標準出力に示しながら、終わるまで動かす。
runServe :: Language -> ((SyncView -> IO ()) -> IO (Either SyncFailure ())) -> IO Outcome
runServe lang serve =
    presentServeEnd lang <$> serve \v -> do
        traverse_ (TIO.hPutStrLn stdout) (presentSyncView lang v)
        -- 出力をファイルやパイプにつないでも、溜めずに示す
        hFlush stdout
