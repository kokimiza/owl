{- | hushway の起動と監督（設計書 9.9.3・9.9.4）。

owl が子プロセスとして hushway を起動し、IPC の口とセッショントークンで互いを確かめてから、
待受・接続を指示し、Peer の認証の署名と検証を受け持つ。hushway には秘密鍵・平文を渡さない。

* 起動：口を作る → hushway を起動し、標準入力でトークンを渡す → 接続した相手の PID を確かめる →
  @Hello@ の版とトークン（定数時間の比較）を確かめる → @Start@・@Connect@ を送る。
* 認証：@AuthChallenge@ に 'Authenticator' の証明を返す（出せなければ辞退する）。
  @PeerProof@ はその接続の Challenge と合わせて検証し、結果を返す。Exporter の値は接続が閉じるまでしか持たない。
* 停止：理由（'EngineStop'）を知らせる。止まった・確認に失敗した場合だけ、回数と間隔を限って起動し直す。
  hushway が止まっても記帳は止めない。

ponytail: Haskell の 'ByteString' は消去できないので、トークン・Exporter の値はメモリに残りうる。
鍵管理（Infrastructure.Crypto）は消去できる ScrubbedBytes を使うが、ここは IPC の符号化が ByteString で受け渡すため使えない。
消去できる型にするには IPC の符号化から変える。
-}
module Infrastructure.Engine
    ( Authenticator (..)
    , SyncHandler (..)
    , EvidencePiece (..)
    , noSync
    , unregistered
    , EngineConfig (..)
    , EngineEvents (..)
    , Engine
    , withEngine
    , announce
    , fetchEvidence
    , scanStorage
    , ScanOutcome (..)
    , givenUp
    , watchBook
    , checkHello
    , sameToken
    , restartAfter
    , exitedOrTimedOut
    , hex
    )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
    ( modifyMVar
    , modifyMVar_
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    , takeMVar
    , tryReadMVar
    )
import Control.Exception (IOException, bracket, finally, try)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Timeout (timeout)

import Data.Map.Strict qualified as Map

import Infrastructure.Engine.Process
import Infrastructure.Engine.Types
import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Pipe
import Infrastructure.Storage.Discovery (liveLeaseAnnouncements)
import Query.NetworkPulse (EngineStop (..))


-- | hushway を監督しながら @body@ を行う。@body@ が終われば hushway を止める。
withEngine :: EngineConfig -> EngineEvents -> (Engine -> IO a) -> IO a
withEngine config events body = do
    engine <-
        Engine
            <$> newMVar Nothing
            <*> newMVar Nothing
            <*> newMVar []
            <*> newEmptyMVar
            <*> newMVar (0, Map.empty)
    stopped <- newEmptyMVar
    let
        run = supervise config events engine >>= putMVar (engineGivenUp engine)
        -- killThread は例外の送達までしか待たない。受信側が始末を追加できなくなってから、
        -- 帳簿のロックを取る最後の処理まで待ち、呼び手にフォルダを返す。
        stop worker = do
            killThread worker
            readMVar stopped
            syncDrain (engineSync config)
    bracket (forkIO (run `finally` putMVar stopped ())) stop \_ -> body engine


{- | 自端末の帳簿の更新を告知する。hushway が動いていなければ 'False' を返し、
起動した（起動し直した）ときに最後の告知を送る（hushway は告知を覚えていない）。
-}
announce :: Engine -> Word64 -> ByteString -> IO Bool
announce engine n hash = do
    modifyMVar_ (engineLatest engine) (const (pure (Just (n, hash))))
    readMVar (engineCurrent engine) >>= \case
        Nothing -> pure False
        Just pipes -> either (const False) (const True) <$> writeMessage pipes (encodeToEngine (Announce n hash))


{- | 帳簿（@root@）の自端末の更新を @interval@ マイクロ秒ごとに確かめ、変わったら番号と要約を告知する（9.9.1）。失効した相手との接続は、ここで切る（eyrie 設計書 11.5）。
保存済みの期限内の Discovery Lease（@owl storage scan@ と受信が保存する）も、増えたら告知する（6.21.5）。
読めない間は告知せず、次の確認で読めれば告知する。
変わっていない間は、何巡そのままかを、受け手が済んだと答えるまで知らせる（分岐の統合の契機。9.11.7）。
ponytail: 定期的な確認だけ。ファイルの変更通知は確認の間隔が問題になれば足す。
-}
watchBook :: Int -> FilePath -> EngineConfig -> Engine -> IO ()
watchBook interval root config engine = go Nothing (Just 0)
    where
        -- quiet：変わっていない巡の数。受け手が済んだと答えたら 'Nothing'
        go announced quiet = do
            revoked <- syncRevoked (engineSync config)
            readMVar (engineCurrent engine) >>= traverse_ \pipes ->
                traverse_ (writeMessage pipes . encodeToEngine . DisconnectPeer) revoked
            digest <- try @IOException (syncAnnouncement (engineSync config))
            next <- case digest of
                Right (Just current@(n, hash))
                    | Just current /= announced -> Just current <$ announce engine n hash
                _ -> pure announced
            quiet' <- case (digest, quiet) of
                (Right current@(Just _), _) | current /= announced -> pure (Just 0)
                (Right (Just _), Just n) -> do
                    done <- syncSettled (engineSync config) (n + 1)
                    pure (if done then Nothing else Just (n + 1))
                _ -> pure quiet
            now <- getCurrentTime
            liveLeaseAnnouncements root now >>= announceLeases engine
            threadDelay interval
            go next quiet'


-- | 認証済みの相手に原本の取得を求める（9.11.8）。hushway が動いていなければ 'False'。
fetchEvidence :: Engine -> UUID -> UUID -> Word64 -> IO Bool
fetchEvidence engine peer evidence offset =
    readMVar (engineCurrent engine) >>= \case
        Nothing -> pure False
        Just pipes ->
            either (const False) (const True)
                <$> writeMessage pipes (encodeToEngine (FetchEvidence peer evidence offset))


{- | Discovery Lease の告知のうち、まだ送っていないものを認証済みの端末へ送る（6.21.5）。
他の端末から届いた分は hushway が既に中継しているので、hushway が重ねて送らない。
告知は owl が署名した不透明なバイト列で、hushway は中身を解釈しない。
hushway が動いていなければ、起動した（起動し直した）ときに送る。
-}
announceLeases :: Engine -> [ByteString] -> IO ()
announceLeases engine current = do
    sent <- modifyMVar (engineLeases engine) (\before -> pure (current, before))
    readMVar (engineCurrent engine) >>= traverse_ \pipes ->
        traverse_ (writeMessage pipes . encodeToEngine . LeaseAnnounce) (filter (`notElem` sent) current)


{- | hushway に保存先のフォルダを走査させる（6.21.5・9.9.2）。

候補の場所・大きさ・ハッシュだけを受け取り、平文の中身は流れない。
hushway が動いていない・時間切れの場合は 'Nothing'（走査できなかったことを
空の結果として見せない）。上限は呼び出し側が決め、hushway が範囲を確かめる。
-}
scanStorage
    :: Engine
    -> Text
    -- ^ 保存先のフォルダ
    -> (Word64, Word64, Word64, Bool)
    -- ^ 件数上限・深さ上限・全体ハッシュの大きさ上限・全体ハッシュを読むか
    -> IO (Maybe ScanOutcome)
scanStorage engine root (entries, depth, fileBytes, full) = do
    reply <- newEmptyMVar
    request <- modifyMVar (engineScans engine) \(next, pending) ->
        pure ((next + 1, Map.insert (next + 1) (reply, []) pending), next + 1)
    sent <-
        readMVar (engineCurrent engine) >>= \case
            Nothing -> pure False
            Just pipes ->
                either (const False) (const True)
                    <$> writeMessage pipes (encodeToEngine (ScanStorage request root entries depth fileBytes full))
    if not sent
        then Nothing <$ forget request
        else do
            outcome <- timeout scanTimeoutMicros (takeMVar reply)
            case outcome of
                Just result -> pure (Just result)
                Nothing -> Nothing <$ forget request
    where
        forget request =
            modifyMVar_ (engineScans engine) \(next, pending) ->
                pure (next, Map.delete request pending)
        -- 大きな保存先の全体ハッシュは時間がかかる。10 分で打ち切る。
        scanTimeoutMicros = 10 * 60 * 1000000


-- | 起動し直すのを諦めていれば、最後に止まった理由（'onStopped' で知らせた後に分かる）。
givenUp :: Engine -> IO (Maybe EngineStop)
givenUp = tryReadMVar . engineGivenUp
