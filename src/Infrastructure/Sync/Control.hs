{-# LANGUAGE CPP #-}

{- | 同期のプロセス（@owl serve@）を、別のプロセス（@owl sync@）から起動・停止・確認する（設計書 9.9.1）。

@
.owl/run/serve.lock          動いている間、OS のロックを持ち続ける（異常終了でも OS が解放する）
.owl/run/stop                停止の要求（中身はない）
.owl/state/sync-status.json  最後の状態（会計データを含まない）
@

動いているかは、PID や時刻ではなくロックで判断する。停止は要求を置いて待つだけで、プロセスを強制終了しない。
-}
module Infrastructure.Sync.Control
    ( SyncFailure (..)
    , syncBook
    , syncReport
    , startSync
    , stopSync

      -- * 同期のプロセスの側
    , whileServing
    , stopRequested
    , saveSyncStatus
    , clearSyncStatus
    , syncStatusFile
    )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (guard, when)
import Data.Aeson (object, (.:), (.:?), (.=))
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Text (Text)
import GHC.IO.Handle (LockMode (ExclusiveLock), hTryLock)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadWriteMode), hClose, openBinaryFile)
import System.Info (os)
import System.Process
    ( CreateProcess (..)
    , ProcessHandle
    , StdStream (UseHandle)
    , createProcess
    , getProcessExitCode
    , proc
    )

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS

import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout (StoreError, readStrict, runDir, stateDir, writeDurably)
import Query.NetworkPulse (EngineStop (..), IoFailure (..), LinkStatus (..), ListenFailure (..))
import Query.SyncView (SavedStatus (..), SyncReport (..), SyncView (..))


#if defined(mingw32_HOST_OS)
import Data.Foldable (for_)
import System.Win32.Types (BOOL, DWORD, HANDLE)
#endif


data SyncFailure
    = -- | 帳簿のフォルダでない（@owl.toml@ がない）
      SyncNoBook FilePath
    | -- | 帳簿の識別を読めない
      SyncStore StoreError
    | -- | この帳簿の同期のプロセスは既に動いている
      AlreadyServing
    | -- | hushway を起動し直しても動かないので終わった
      EngineGaveUp EngineStop
    | -- | 起動したが、待受を確かめられないまま時間切れになった（プロセスは止めていない）
      StartUnconfirmed
    | -- | 起動できない、または起動したプロセスが理由を残さずに終わった
      StartFailed
    | -- | 停止を要求したが、時間内に終わらなかった
      StopUnconfirmed
    deriving stock (Eq, Show)


syncStatusFile, lockFile, stopFile :: FilePath -> FilePath
syncStatusFile root = stateDir root </> "sync-status.json"
lockFile root = runDir root </> "serve.lock"
stopFile root = runDir root </> "stop"


-- | 帳簿のフォルダであることを確かめる（別のフォルダに @.owl/@ を作らない・「動いていない」と答えない）。
syncBook :: FilePath -> IO (Either SyncFailure ())
syncBook root =
    loadIdentity root >>= \case
        Left e -> pure (Left (SyncStore e))
        Right Nothing -> pure (Left (SyncNoBook root))
        Right (Just _) -> pure (Right ())


inBook :: FilePath -> IO (Either SyncFailure a) -> IO (Either SyncFailure a)
inBook root action = syncBook root >>= either (pure . Left) (const action)


syncReport :: FilePath -> IO SyncReport
syncReport root = SyncReport <$> isServing root <*> loadSyncStatus root


{- | @exe serve --book root options…@ を、この端末の画面から切り離して起動し、待受を確かめるまで待つ。
動かなければ、起動したプロセスが残した理由を返す。
-}
startSync :: FilePath -> [String] -> FilePath -> IO (Either SyncFailure SyncView)
startSync exe options root = inBook root do
    serving <- isServing root
    if serving
        then pure (Left AlreadyServing)
        else do
            -- 前回の状態を、今回の結果と取り違えない
            clearSyncStatus root
            spawned <- try @IOException detached
            either (const (pure (Left StartFailed))) (confirm startPolls) spawned
    where
        detached = do
            input <- nullHandle
            output <- nullHandle
            errors <- nullHandle
            keepStandardHandles
            (_, _, _, process) <-
                createProcess
                    (proc exe (["serve", "--book", root] <> options)) {
                        std_in = UseHandle input
                        , std_out = UseHandle output
                        , std_err = UseHandle errors
                        , detach_console = True
                        , -- Unix では new_session が新しいグループも作る（先にグループを作ると、セッションを作れない）
                          create_group = os == "mingw32"
                        , new_session = True
                        , -- 呼び出し側の出力パイプ等を引き継がない（読み手が待ち続けないように）
                          close_fds = True
                        }
            pure process
        confirm :: Int -> ProcessHandle -> IO (Either SyncFailure SyncView)
        confirm polls process = do
            -- 終わったかを先に見る：その後に読む状態は、終わる前に残したものを含む
            exited <- getProcessExitCode process
            report <- syncReport root
            case (exited, reportStatus report) of
                (Nothing, SavedStatus v) | reportServing report, syncLink v == Online -> pure (Right v)
                (Just _, SavedStatus v) | EngineLost stop <- syncLink v -> pure (Left (EngineGaveUp stop))
                (Just _, _) -> pure (Left StartFailed)
                _
                    | polls <= 0 -> pure (Left StartUnconfirmed)
                    | otherwise -> threadDelay pollInterval >> confirm (polls - 1) process


{- | 停止を要求し、終わるまで待つ。動いていなければ何もせず 'False'。
要求は終わるまで置き直す（相手が起動の途中で古い要求を片付けても、届くようにする）。
-}
stopSync :: FilePath -> IO (Either SyncFailure Bool)
stopSync root = inBook root do
    serving <- isServing root
    if serving then go stopPolls else pure (Right False)
    where
        go :: Int -> IO (Either SyncFailure Bool)
        go polls = do
            BS.writeFile (stopFile root) BS.empty
            threadDelay pollInterval
            serving <- isServing root
            case () of
                _
                    | not serving -> Right True <$ removeQuietly (stopFile root)
                    | polls <= 0 -> pure (Left StopUnconfirmed)
                    | otherwise -> go (polls - 1)


-- | 100 ミリ秒ごとに確かめる。起動は hushway の起動し直し（1・2・4 秒）を待てる長さにする。
pollInterval, startPolls, stopPolls :: Int
pollInterval = 100000
startPolls = 150
stopPolls = 150


-- * 同期のプロセスの側


-- | この帳簿の唯一の同期のプロセスとして @action@ を行う。前に残った停止の要求は捨てる。
whileServing :: FilePath -> IO a -> IO (Either SyncFailure a)
whileServing root action = inBook root do
    createDirectoryIfMissing True (runDir root)
    bracket (acquire lockAttempts) (traverse_ hClose) \case
        Nothing -> pure (Left AlreadyServing)
        Just _ -> removeQuietly (stopFile root) >> Right <$> action
    where
        -- 動いているかの確認（'isServing'）が一瞬だけロックを持つので、少しだけ待って試し直す
        lockAttempts = 5
        acquire :: Int -> IO (Maybe Handle)
        acquire attempts =
            tryLock root >>= \case
                Nothing | attempts > 1 -> threadDelay 50000 >> acquire (attempts - 1)
                held -> pure held


stopRequested :: FilePath -> IO Bool
stopRequested = doesFileExist . stopFile


isServing :: FilePath -> IO Bool
isServing root = do
    started <- doesFileExist (lockFile root)
    if started then bracket (tryLock root) (traverse_ hClose) (pure . null) else pure False


-- | OS のロックを取る。ほかが持っていれば（開けない場合を含む）'Nothing'。閉じれば解放される。
tryLock :: FilePath -> IO (Maybe Handle)
tryLock root =
    try @IOException (openBinaryFile (lockFile root) ReadWriteMode) >>= \case
        Left _ -> pure Nothing
        Right h -> do
            held <- hTryLock h ExclusiveLock
            if held then pure (Just h) else Nothing <$ hClose h


-- | 読み手が開いている間は Windows で置き換えられないことがある。書けなければ 'False'（呼び出す側が次の機会に書く）。
saveSyncStatus :: FilePath -> SyncView -> IO Bool
saveSyncStatus root v =
    either (const False) (const True)
        <$> try @IOException (writeDurably root True (syncStatusFile root) (Aeson.encode (statusValue v)))


clearSyncStatus :: FilePath -> IO ()
clearSyncStatus = removeQuietly . syncStatusFile


loadSyncStatus :: FilePath -> IO SavedStatus
loadSyncStatus root = do
    exists <- doesFileExist (syncStatusFile root)
    if not exists
        then pure NoStatus
        else do
            bytes <- try @IOException (readStrict (syncStatusFile root))
            pure (maybe UnreadableStatus SavedStatus (either (const Nothing) decodeStatus bytes))
    where
        decodeStatus bytes = Aeson.decodeStrict bytes >>= Aeson.parseMaybe statusParser


-- | なければ何もしない。読み手が開いていて消せなければ、少し待って試し直す。
removeQuietly :: FilePath -> IO ()
removeQuietly path = go (10 :: Int)
    where
        go attempts = do
            exists <- doesFileExist path
            when exists do
                removed <- try @IOException (removeFile path)
                case removed of
                    Left _ | attempts > 1 -> threadDelay 50000 >> go (attempts - 1)
                    _ -> pure ()


{- | 入出力の捨て場所。標準入出力を閉じたまま起動すると、後で開いたファイルが標準出力とみなされる。
GHC は @NUL@ を普通のファイル名として扱うので、デバイスの名前で開く。
-}
nullHandle :: IO Handle
nullHandle = openBinaryFile (if os == "mingw32" then "\\\\.\\NUL" else "/dev/null") ReadWriteMode


{- | 自分の標準入出力を、起動するプロセスに引き継がせない。
Windows は引き継げるハンドルをすべて渡すので、そのままでは @owl sync start@ の出力を読む側が、同期が終わるまで待ち続ける。
Unix では、起動するときに標準入出力が置き換わるので要らない。
-}
keepStandardHandles :: IO ()
#if defined(mingw32_HOST_OS)
keepStandardHandles =
    -- STD_INPUT_HANDLE・STD_OUTPUT_HANDLE・STD_ERROR_HANDLE（DWORD の -10・-11・-12）。つながっていないものは失敗するが、引き継がれもしない
    for_ [maxBound - 9, maxBound - 10, maxBound - 11] \standard -> do
        handle <- c_GetStdHandle standard
        c_SetHandleInformation handle handleFlagInherit 0
    where
        handleFlagInherit = 1


foreign import ccall unsafe "windows.h GetStdHandle"
    c_GetStdHandle :: DWORD -> IO HANDLE


foreign import ccall unsafe "windows.h SetHandleInformation"
    c_SetHandleInformation :: HANDLE -> DWORD -> DWORD -> IO BOOL
#else
keepStandardHandles = pure ()
#endif


-- * 状態の符号化


statusVersion :: Int
statusVersion = 1


statusValue :: SyncView -> Aeson.Value
statusValue v =
    object
        [ "version" .= statusVersion
        , "link" .= linkName (syncLink v)
        , "address" .= syncAddress v
        , "peers" .= syncPeers v
        , "startedAt" .= syncStartedAt v
        , "changedAt" .= syncChangedAt v
        ]


statusParser :: Aeson.Value -> Aeson.Parser SyncView
statusParser = Aeson.withObject "sync status" \o -> do
    version <- o .: "version"
    guard (version == statusVersion)
    name <- o .: "link"
    link <- maybe (fail "unknown link") pure (lookup name linkNames)
    SyncView link <$> o .:? "address" <*> o .: "peers" <*> o .: "startedAt" <*> o .: "changedAt"


linkName :: LinkStatus -> Maybe Text
linkName link = fst <$> find ((== link) . snd) linkNames


-- | 状態とその名前。ここにない名前は読まない。
linkNames :: [(Text, LinkStatus)]
linkNames =
    [ ("starting", EngineAbsent)
    , ("online", Online)
    , ("network-down", Unreachable NetworkDown)
    , ("network-unreachable", Unreachable NetworkUnreachable)
    , ("host-unreachable", Unreachable HostUnreachable)
    , ("connection-reset", Unreachable ConnectionReset)
    , ("io-failure", Unreachable OtherIoFailure)
    , ("engine-missing", EngineLost EngineMissing)
    , ("engine-crashed", EngineLost EngineCrashed)
    , ("engine-untrusted", EngineLost EngineUntrusted)
    , ("peer-id-unreadable", EngineLost PeerIdUnreadable)
    , ("address-in-use", EngineLost (ListenFailed AddressInUse))
    , ("address-not-available", EngineLost (ListenFailed AddressNotAvailable))
    , ("permission-denied", EngineLost (ListenFailed PermissionDenied))
    , ("tls-failure", EngineLost (ListenFailed TlsFailure))
    , ("listen-failed", EngineLost (ListenFailed OtherListenFailure))
    ]
