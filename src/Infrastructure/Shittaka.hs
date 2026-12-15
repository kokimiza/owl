{- | shittaka（探索検索）の起動と対話（要件定義 8.31、DEC-041、設計書 9.9.1）。

探索検索のたびに shittaka を子プロセスとして一度だけ起動する。hushway と同じ IPC の口とセッショントークンで
互いを確かめてから、'Query.ExploratorySearch' の射影とクエリだけを渡し、候補の識別子とスコアを受け取る。
shittaka の索引は揮発性で、終わると shittaka が消す（索引の保存方式は 8.31.6 の決定）。
鍵・正本・証憑の原本・所在は渡さない。どの失敗も探索検索だけを使えなくし、記帳と法定検索は止めない（FR-SRH-007）。
-}
module Infrastructure.Shittaka (exploreOnce) where

import Control.Exception (IOException, finally, try)
import Data.Text (Text)
import System.Entropy (getEntropy)
import System.IO (hClose, hPutStr)
import System.Process
    ( CreateProcess (..)
    , StdStream (..)
    , createProcess
    , getPid
    , proc
    , terminateProcess
    , waitForProcess
    )

import Infrastructure.Engine (exitedOrTimedOut, hex, sameToken)
import Infrastructure.Ipc.Message (tokenLength)
import Infrastructure.Ipc.Pipe
import Infrastructure.Ipc.Search
import Query.ExploratorySearch


-- | 実行ファイル @exe@ の shittaka に射影を渡し、クエリの候補（識別子とスコア、shittaka が並べた順）を得る。
exploreOnce
    :: FilePath -> [SearchDocument] -> ExploreQuery -> IO (Either ExploreUnavailable [(Text, Float)])
exploreOnce exe documents query = do
    name <- newPipeName
    openPipes name >>= \case
        Left _ -> pure (Left SearchStopped)
        Right pipes -> session name pipes `finally` closePipes pipes
    where
        session name pipes = do
            token <- getEntropy tokenLength
            spawned <-
                try @IOException $
                    createProcess
                        (proc exe ["--pipe", name]) {std_in = CreatePipe, std_out = NoStream, std_err = NoStream}
            case spawned of
                Left _ -> pure (Left SearchMissing)
                Right (Just stdin, _, _, process) ->
                    (`finally` (terminateProcess process >> waitForProcess process)) do
                        sent <- try @IOException (hPutStr stdin (hex token <> "\n") >> hClose stdin)
                        pid <- getPid process
                        case (sent, pid) of
                            (Right (), Just p) ->
                                acceptPipes pipes p (exitedOrTimedOut process) >>= \case
                                    Left WrongClient -> pure (Left SearchUntrusted)
                                    Left _ -> pure (Left SearchStopped)
                                    Right () -> converse token pipes
                            _ -> pure (Left SearchStopped)
                Right _ -> pure (Left SearchStopped)
        converse token pipes =
            receive pipes >>= \case
                Just (SearchHello version offered)
                    | version == searchVersion && sameToken token offered -> do
                        -- 拒否された（口が閉じた）ら送るのをやめ、拒否の理由を読む
                        sendAll pipes (map SendDocument documents <> [SendQuery query])
                        answer <$> receive pipes
                Just _ -> pure (Left SearchUntrusted)
                Nothing -> pure (Left SearchStopped)
        answer = \case
            Just (SearchResults candidates) -> Right candidates
            Just (SearchRefused why) -> Left (SearchRejected why)
            _ -> Left SearchStopped


sendAll :: Pipes -> [ToSearch] -> IO ()
sendAll pipes = \case
    [] -> pure ()
    m : rest -> writeMessage pipes (encodeToSearch m) >>= either (const (pure ())) (const (sendAll pipes rest))


-- | 次のメッセージ。口が閉じた・読めない・定義に合わなければ 'Nothing'。
receive :: Pipes -> IO (Maybe FromSearch)
receive pipes = either (const Nothing) (>>= decodeFromSearch) <$> readMessage pipes
