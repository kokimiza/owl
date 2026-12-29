-- | 同期のプロセスの起動・停止・確認（設計書 9.9.1、FR-SYN-009・FR-DST-002）。
module Infrastructure.Sync.ControlSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), bracket, throwIO, try)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeDirectory)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Shared.Id (Id (..))
import Infrastructure.Store.Identity (saveIdentity)
import Infrastructure.Sync.Control
import Query.NetworkPulse
import Query.SyncView
import Support.Platform (hushwayExecutable, within)
import Support.Store (initializeTestBook, otherPeer, testPeer)
import Support.TempDir (withTempDir)


view :: LinkStatus -> SyncView
view link = SyncView link (Just "127.0.0.1:4433") [testPeer, otherPeer] at at []
    where
        at = UTCTime (fromGregorian 2026 12 14) 3600


-- | 状態として起こりうるすべての値。
links :: [LinkStatus]
links =
    [EngineAbsent, Online]
        <> map Unreachable [NetworkDown, NetworkUnreachable, HostUnreachable, ConnectionReset, OtherIoFailure]
        <> map EngineLost [EngineMissing, EngineCrashed, EngineUntrusted, PeerIdUnreadable]
        <> map
            (EngineLost . ListenFailed)
            [AddressInUse, AddressNotAvailable, PermissionDenied, TlsFailure, OtherListenFailure]


withBook :: (FilePath -> IO a) -> IO a
withBook body = withTempDir \root -> initializeTestBook testPeer root >> body root


spec :: Spec
spec = describe "Infrastructure.Sync.Control" $ within 20 do
    describe "the saved status" $ do
        it "FR-SYN-009 reads back every state it can save" $ withBook \root ->
            for_ links \link -> do
                saveSyncStatus root (view link) `shouldReturn` True
                syncReport root `shouldReturn` SyncReport False (SavedStatus (view link))
        it "FR-SYN-009 says there is none before the first start, and after it is cleared" $ withBook \root -> do
            syncReport root `shouldReturn` SyncReport False NoStatus
            saveSyncStatus root (view Online) `shouldReturn` True
            clearSyncStatus root
            clearSyncStatus root
            syncReport root `shouldReturn` SyncReport False NoStatus
        it "FR-SYN-009 does not take a broken or unknown status for a missing or working one" $ withBook \root -> do
            createDirectoryIfMissing True (takeDirectory (syncStatusFile root))
            for_
                [ ""
                , "{"
                , "{}"
                , "{\"version\":2,\"link\":\"online\",\"peers\":[],\"startedAt\":\"2026-12-14T00:00:00Z\",\"changedAt\":\"2026-12-14T00:00:00Z\"}"
                , "{\"version\":1,\"link\":\"fine\",\"peers\":[],\"startedAt\":\"2026-12-14T00:00:00Z\",\"changedAt\":\"2026-12-14T00:00:00Z\"}"
                ]
                \bytes -> do
                    BS.writeFile (syncStatusFile root) bytes
                    syncReport root `shouldReturn` SyncReport False UnreadableStatus
    describe "whileServing" $ do
        it "FR-SYN-009 reports serving only while it runs, whatever the saved status says" $ withBook \root -> do
            _ <- saveSyncStatus root (view Online)
            reportServing <$> syncReport root `shouldReturn` False
            (reportServing <$$> whileServing root (syncReport root)) `shouldReturn` Right True
            reportServing <$> syncReport root `shouldReturn` False
        it "NFR-REL-004 refuses a second one for the same book, and allows another book" $ withBook \root -> do
            whileServing root (whileServing root (pure ())) `shouldReturn` Right (Left AlreadyServing)
            withBook \another -> whileServing root (whileServing another (pure ())) `shouldReturn` Right (Right ())
        it "NFR-REL-005 can start again after the previous one failed" $ withBook \root -> do
            failed <- try (whileServing root (throwIO (ErrorCall "stopped")))
            failed `shouldBe` (Left (ErrorCall "stopped") :: Either ErrorCall (Either SyncFailure ()))
            whileServing root (pure ()) `shouldReturn` Right ()
        it "refuses a folder that is not a book, leaving nothing behind" $ withTempDir \root -> do
            whileServing root (pure ()) `shouldReturn` Left (SyncNoBook root)
            doesFileExist (syncStatusFile root) `shouldReturn` False
    describe "stopSync" $ do
        it "says nothing was running instead of claiming it stopped something" $ withBook \root -> do
            stopSync root `shouldReturn` Right False
            -- 要求を残すと、次に始めたプロセスがすぐに止まる
            whileServing root (stopRequested root) `shouldReturn` Right False
        it "asks the running one to stop and waits until it has" $ withBook \root -> do
            ready <- newEmptyMVar
            done <- newEmptyMVar
            _ <- forkIO do
                r <- whileServing root (putMVar ready () >> waitForStop root)
                putMVar done r
            takeMVar ready
            stopSync root `shouldReturn` Right True
            takeMVar done `shouldReturn` Right ()
            reportServing <$> syncReport root `shouldReturn` False
        it "ignores a request left over from before it started" $ withBook \root -> do
            ready <- newEmptyMVar
            finish <- newEmptyMVar
            done <- newEmptyMVar
            -- 要求を見ないまま終わるプロセス：要求のファイルが残る
            _ <- forkIO (whileServing root (putMVar ready () >> takeMVar finish) >>= putMVar done)
            takeMVar ready
            _ <- forkIO (void (stopSync root))
            untilRequested root
            putMVar finish ()
            takeMVar done `shouldReturn` Right ()
            whileServing root (stopRequested root) `shouldReturn` Right False
    describe "startSync" $ do
        it "refuses a folder that is not a book before starting anything" $ withTempDir \root ->
            startSync "no-such-owl" [] root `shouldReturn` Left (SyncNoBook root)
        it "says it did not start when the program cannot run" $ withBook \root ->
            startSync "no-such-owl" [] root `shouldReturn` Left StartFailed
    describe "owl itself" do
        it "FR-SYN-009 starts apart from this process, refuses a second start, and stops when asked" $ withOwl \owl root -> do
            hushway <- hushwayExecutable
            withEnv "OWL_HUSHWAY" hushway do
                started <- startSync owl ["--listen", "127.0.0.1:0"] root
                (syncLink <$> started) `shouldBe` Right Online
                startSync owl ["--listen", "127.0.0.1:0"] root `shouldReturn` Left AlreadyServing
                stopSync root `shouldReturn` Right True
                syncReport root `shouldReturn` SyncReport False NoStatus
        it "FR-SYN-009 does not keep the output of `owl sync start` open" $ withOwl \owl root -> do
            hushway <- hushwayExecutable
            withEnv "OWL_HUSHWAY" hushway do
                -- 出力を最後まで読む：起動したプロセスが出力を持ち続けると、読み終わらない（読み取りは中断できないので別のスレッドで行う）
                output <- newEmptyMVar
                _ <-
                    forkIO
                        ( readProcessWithExitCode owl ["sync", "start", "--book", root, "--listen", "127.0.0.1:0"] ""
                            >>= putMVar output
                        )
                finished <- timeout 10000000 (takeMVar output)
                stopSync root `shouldReturn` Right True
                ((\(code, _, _) -> code) <$> finished) `shouldBe` Just ExitSuccess
        it "NFR-REL-005 tells why when hushway cannot run" $ withOwl \owl root ->
            withEnv "OWL_HUSHWAY" "no-such-hushway" $
                startSync owl ["--listen", "127.0.0.1:0"] root `shouldReturn` Left (EngineGaveUp EngineMissing)
    where
        -- 本物の owl を、鍵のない帳簿と一時の端末 ID で動かす（利用者の設定に触れない）
        withOwl body = withTempDir \home -> withTempDir \root -> do
            owl <- findExecutable "owl" >>= maybe (fail "owl is not on PATH (run with cabal test)") pure
            saveIdentity root (Id testPeer)
            withEnv "XDG_DATA_HOME" home (withEnv "XDG_CONFIG_HOME" home (body owl root))
        withEnv name value action =
            bracket (lookupEnv name <* setEnv name value) (maybe (unsetEnv name) (setEnv name)) (const action)
        f <$$> action = fmap (fmap f) action
        waitForStop root = stopRequested root >>= \r -> if r then pure () else threadDelay 20000 >> waitForStop root
        untilRequested = waitForStop
