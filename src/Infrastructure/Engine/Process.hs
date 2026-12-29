-- | エンジンの起動・監督・再起動。
module Infrastructure.Engine.Process
    ( checkHello
    , sameToken
    , restartAfter
    , supervise
    , runOnce
    , deliverScan
    , readAll
    , helper
    , exitedOrTimedOut
    , hex
    )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar
    ( MVar
    , modifyMVar
    , modifyMVar_
    , newEmptyMVar
    , putMVar
    , readMVar
    , takeMVar
    )
import Control.Exception (IOException, finally, try)
import Control.Monad (when)
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import Data.Char (intToDigit)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import System.Entropy (getEntropy)
import System.IO (hClose, hPutStr)
import System.Process
    ( CreateProcess (..)
    , ProcessHandle
    , StdStream (..)
    , createProcess
    , getPid
    , getProcessExitCode
    , proc
    , terminateProcess
    , waitForProcess
    )

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Infrastructure.Engine.Types
import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Pipe
import Query.NetworkPulse (EngineStop (..), Telemetry (..))


-- | hushway の名乗り：版が一致し、トークンが一致する（定数時間で比べる）。
checkHello :: ByteString -> FromEngine -> Bool
checkHello token = \case
    Hello version offered -> version == protocolVersion && sameToken token offered
    _ -> False


-- | セッショントークンが一致する（長さが同じで、中身を定数時間で比べる）。
sameToken :: ByteString -> ByteString -> Bool
sameToken token offered =
    BS.length offered == BS.length token
        && BS.foldl' (.|.) 0 (BS.packZipWith xor offered token) == 0


{- | 止まった理由と、待受に至らずに続いた起動の回数（待受まで至ったら 0）から、起動し直すまでの待ち（マイクロ秒）。
設定や環境の問題（実行ファイルがない・待受できない）は起動し直しても直らないので 'Nothing'。
-}
restartAfter :: EngineStop -> Int -> Maybe Int
restartAfter stop failures = case stop of
    EngineMissing -> Nothing
    ListenFailed _ -> Nothing
    EngineCrashed -> backoff
    EngineUntrusted -> backoff
    PeerIdUnreadable -> Nothing
    where
        backoff
            | failures < maxFailures = Just (1000000 * 2 ^ failures)
            | otherwise = Nothing
        maxFailures = 3


-- | 起動し直しながら動かし続け、諦めたら最後の理由を返す。
supervise :: EngineConfig -> EngineEvents -> Engine -> IO EngineStop
supervise config events engine = go 0
    where
        go failures = do
            (stop, listened) <- runOnce config events engine
            onStopped events stop
            let
                failures' = if listened then 0 else failures + 1
            case restartAfter stop failures' of
                Nothing -> pure stop
                Just delay -> threadDelay delay >> go failures'


-- | hushway を一度起動し、止まるまで仲立ちする。止まった理由と、待受まで至ったか。
runOnce :: EngineConfig -> EngineEvents -> Engine -> IO (EngineStop, Bool)
runOnce config events engine = do
    name <- newPipeName
    openPipes name >>= \case
        Left _ -> pure (EngineCrashed, False)
        Right pipes -> do
            helpers <- newIORef []
            listened <- newIORef False
            stop <-
                session name pipes helpers listened
                    `finally` (readIORef helpers >>= traverse_ takeMVar >> closePipes pipes)
            (stop,) <$> readIORef listened
    where
        session name pipes helpers listened = do
            token <- getEntropy tokenLength
            spawned <-
                try @IOException $
                    createProcess
                        (proc (engineExecutable config) ["--pipe", name]) {
                            std_in = CreatePipe
                            , std_out = NoStream
                            , std_err = NoStream
                            }
            case spawned of
                Left _ -> pure EngineMissing
                Right (Just stdin, _, _, process) ->
                    (`finally` (terminateProcess process >> waitForProcess process)) do
                        sent <- try @IOException (hPutStr stdin (hex token <> "\n") >> hClose stdin)
                        pid <- getPid process
                        case (sent, pid) of
                            (Right (), Just p) ->
                                helper helpers (acceptPipes pipes p (exitedOrTimedOut process)) >>= \case
                                    Left WrongClient -> pure EngineUntrusted
                                    Left _ -> pure EngineCrashed
                                    Right () -> greet token pipes helpers listened
                            _ -> pure EngineCrashed
                Right _ -> pure EngineCrashed
        greet token pipes helpers listened = do
            inbox <- newChan
            done <- newEmptyMVar
            atomicModifyIORef' helpers (\hs -> (done : hs, ()))
            _ <- forkIO (readAll pipes (writeChan inbox) `finally` putMVar done ())
            readChan inbox >>= \case
                Just (Just hello) | checkHello token hello -> do
                    started <-
                        mapM
                            (writeMessage pipes . encodeToEngine)
                            ( Start (enginePeer config) (engineListen config) (engineDiscovery config)
                                : map Connect (engineDial config)
                            )
                    if all (either (const False) (const True)) started
                        then
                            ( do
                                -- 口を公開してから最後の告知を読む（その間の 'announce' はどちらかが送る）
                                modifyMVar_ (engineCurrent engine) (const (pure (Just pipes)))
                                readMVar (engineLatest engine) >>= traverse_ (\(n, hash) -> send pipes (Announce n hash))
                                readMVar (engineLeases engine) >>= traverse_ (send pipes . LeaseAnnounce)
                                relay pipes inbox listened Map.empty
                            )
                                `finally` modifyMVar_ (engineCurrent engine) (const (pure Nothing))
                        else pure EngineCrashed
                Just Nothing -> pure EngineUntrusted
                Just (Just _) -> pure EngineUntrusted
                Nothing -> pure EngineCrashed
        relay pipes inbox listened challenges =
            readChan inbox >>= \case
                Nothing -> pure EngineCrashed
                Just Nothing -> pure EngineUntrusted
                Just (Just message) -> case message of
                    StartFailed failure -> pure (ListenFailed failure)
                    Hello _ _ -> pure EngineUntrusted
                    AuthChallenge conn exporter role claimed -> do
                        proof <- authProve (engineAuthenticator config) exporter role claimed
                        send pipes (maybe (AuthDecline conn) (AuthProof conn) (proof >>= limited))
                        relay pipes inbox listened (Map.insert conn (exporter, role, claimed) challenges)
                    PeerProof conn proof -> do
                        accepted <- case Map.lookup conn challenges of
                            Just (exporter, role, claimed) -> authVerify (engineAuthenticator config) exporter role claimed proof
                            Nothing -> pure False
                        send pipes (PeerVerdict conn accepted)
                        relay pipes inbox listened challenges
                    ConnectionClosed conn -> relay pipes inbox listened (Map.delete conn challenges)
                    PeerAuthenticated conn peer -> do
                        greeting <- syncAuthenticated (engineSync config) peer
                        traverse_ (send pipes . SendGreeting conn) greeting
                        payload <- authPair (engineAuthenticator config) peer
                        case payload >>= limitedPair of
                            Just bytes -> send pipes (PairPayload conn bytes)
                            Nothing -> pure ()
                        relay pipes inbox listened challenges
                    PairReceived conn payload -> do
                        reply <- case Map.lookup conn challenges of
                            Just (_, _, claimed) ->
                                authPaired (engineAuthenticator config) claimed payload
                            Nothing -> pure Nothing
                        case reply >>= limitedPair of
                            Just bytes -> send pipes (PairPayload conn bytes)
                            Nothing -> pure ()
                        relay pipes inbox listened challenges
                    ManifestAnnounced conn origin _seq _hash -> do
                        send pipes (SyncNow 0)
                        greeting <- syncAuthenticated (engineSync config) origin
                        traverse_ (send pipes . SendGreeting conn) greeting
                        relay pipes inbox listened challenges
                    InventoryRequest request from -> do
                        (ids, cut) <- syncInventory (engineSync config) from
                        send pipes (Inventory request (BS.concat (map uuidBytes' ids)))
                        traverse_ (\peer -> when cut (send pipes (DisconnectPeer peer))) from
                        relay pipes inbox listened challenges
                    ObjectRequest request objectId from -> do
                        (body, cut) <- syncObject (engineSync config) from objectId
                        send
                            pipes
                            ( maybe
                                (ObjectMissing request objectId)
                                (\(priority, bytes) -> ObjectData request objectId bytes priority)
                                body
                            )
                        when cut (send pipes (DisconnectPeer from))
                        relay pipes inbox listened challenges
                    ManifestRequest request from -> do
                        (manifest, cut) <- syncManifest (engineSync config) from
                        case manifest of
                            Just (manifestSeq, body) -> send pipes (ManifestData request manifestSeq body)
                            Nothing -> send pipes (ManifestData request 0 BS.empty)
                        when cut (send pipes (DisconnectPeer from))
                        relay pipes inbox listened challenges
                    ReceivedObject _ from objectId _hash body -> do
                        cut <- syncReceived (engineSync config) from objectId body
                        when cut (send pipes (DisconnectPeer from))
                        relay pipes inbox listened challenges
                    ReceivedManifest _ from body -> do
                        cut <- syncReceivedManifest (engineSync config) from body
                        when cut (send pipes (DisconnectPeer from))
                        relay pipes inbox listened challenges
                    GreetingReceived conn from body -> do
                        (parcels, cut) <- syncGreeting (engineSync config) from body
                        traverse_ (send pipes . SendParcel conn) parcels
                        when cut (send pipes (Disconnect conn))
                        relay pipes inbox listened challenges
                    ParcelReceived conn from body -> do
                        cut <- syncParcel (engineSync config) from body
                        when cut (send pipes (Disconnect conn))
                        relay pipes inbox listened challenges
                    EvidenceRequest request _conn from evidence offset -> do
                        piece <- syncEvidence (engineSync config) from evidence offset
                        case piece of
                            Left reason -> send pipes (EvidenceRefused request reason)
                            Right p ->
                                send
                                    pipes
                                    ( EvidenceData
                                        request
                                        (pieceOffset p)
                                        (pieceTotal p)
                                        (pieceWrappedKey p)
                                        (pieceNonce p)
                                        (pieceCiphertext p)
                                        (pieceHash p)
                                    )
                        relay pipes inbox listened challenges
                    EvidenceChunk _ from evidence offset total wrapped nonce ciphertext hash -> do
                        syncEvidenceChunk
                            (engineSync config)
                            (EvidencePiece from evidence offset total wrapped nonce ciphertext hash)
                        relay pipes inbox listened challenges
                    EvidenceFailed from evidence reason -> do
                        syncEvidenceFailed (engineSync config) from evidence reason
                        relay pipes inbox listened challenges
                    LeaseAnnounced _conn from announcement -> do
                        syncLeaseAnnounced (engineSync config) from announcement
                        relay pipes inbox listened challenges
                    ScanResult request candidates skipped truncated failure done -> do
                        deliverScan engine request candidates skipped truncated failure done
                        relay pipes inbox listened challenges
                    EngineTelemetry telemetry -> do
                        case telemetry of
                            Listening _ -> atomicModifyIORef' listened (const (True, ()))
                            _ -> pure ()
                        onTelemetry events telemetry
                        relay pipes inbox listened challenges
        send pipes message = () <$ writeMessage pipes (encodeToEngine message)
        limited proof
            | BS.length proof <= proofLimit = Just proof
            | otherwise = Nothing
        limitedPair payload
            | BS.length payload <= pairPayloadLimit = Just payload
            | otherwise = Nothing


-- | 走査の応答を集め、最後の分割で待っている呼び出しへ渡す。知らない要求番号は捨てる。
deliverScan
    :: Engine -> Word64 -> [ScanCandidate] -> Word64 -> Bool -> Maybe ScanFailure -> Bool -> IO ()
deliverScan engine request candidates skipped truncated failure done = do
    ready <- modifyMVar (engineScans engine) \(next, pending) ->
        case Map.lookup request pending of
            Nothing -> pure ((next, pending), Nothing)
            Just (reply, gathered)
                | not done ->
                    pure ((next, Map.insert request (reply, gathered <> candidates) pending), Nothing)
                | otherwise ->
                    pure
                        ( (next, Map.delete request pending)
                        , Just
                            ( reply
                            , case failure of
                                Just problem -> ScanFailed problem
                                Nothing -> ScanDone (gathered <> candidates) skipped truncated
                            )
                        )
    case ready of
        Just (reply, outcome) -> putMVar reply outcome
        Nothing -> pure ()


{- | 読めたメッセージを順に渡す。'Nothing' は口が閉じた・読めない（ここで終わる）、
@Just Nothing@ は定義に合わないメッセージ（ここで終わる）。
-}
readAll :: Pipes -> (Maybe (Maybe FromEngine) -> IO ()) -> IO ()
readAll pipes deliver =
    readMessage pipes >>= \case
        Right (Just body) -> case decodeFromEngine body of
            Just message -> deliver (Just (Just message)) >> readAll pipes deliver
            Nothing -> deliver (Just Nothing)
        _ -> deliver Nothing


-- | 別のスレッドで行い、結果を待つ（待つ側は止められる）。口を閉じる前に、終わるのを待つ。
helper :: IORef [MVar ()] -> IO a -> IO a
helper helpers action = do
    result <- newEmptyMVar
    done <- newEmptyMVar
    atomicModifyIORef' helpers (\hs -> (done : hs, ()))
    _ <- forkIO ((action >>= putMVar result) `finally` putMVar done ())
    takeMVar result


-- | 子プロセス（hushway・shittaka）が接続してくるのを待つのをやめるとき：プロセスが終わったか、上限（10 秒）を過ぎた。
exitedOrTimedOut :: ProcessHandle -> IO ()
exitedOrTimedOut process = go (0 :: Int)
    where
        step = 50000
        go waited
            | waited >= 10000000 = pure ()
            | otherwise =
                getProcessExitCode process >>= \case
                    Just _ -> pure ()
                    Nothing -> threadDelay step >> go (waited + step)


hex :: ByteString -> String
hex = concatMap (\b -> map (intToDigit . fromIntegral) [b `div` 16, b `mod` 16]) . BS.unpack
