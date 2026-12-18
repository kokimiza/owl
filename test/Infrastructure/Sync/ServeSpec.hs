-- | 同期のプロセスの本体（設計書 9.9.1、FR-SYN-009・NFR-REL-005）。
module Infrastructure.Sync.ServeSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS

import Infrastructure.Engine (EngineConfig (..), noSync, unregistered)
import Infrastructure.Ipc.Message (parseAddress)
import Infrastructure.Sync.Control
import Infrastructure.Sync.Serve (serveBook)
import Query.NetworkPulse
import Query.SyncView
import Support.Platform (hushwayExecutable, within)
import Support.Store (initializeTestBook, testKeys, testPeer)
import Support.TempDir (withTempDir)


config :: FilePath -> IO EngineConfig
config exe = do
    listen <- maybe (fail "address") pure (parseAddress "127.0.0.1:0")
    pure (EngineConfig exe testPeer listen [] unregistered BS.empty noSync)


spec :: Spec
spec = describe "serveBook" $ within 30 do
    it "refuses a folder that is not a book" $ withTempDir \root -> do
        cfg <- config "no-such-hushway"
        serveBook testKeys root cfg (const (pure ())) `shouldReturn` Left (SyncNoBook root)
    it "NFR-REL-005 ends and keeps the reason when hushway cannot run" $ withTempDir \root -> do
        initializeTestBook testPeer root
        cfg <- config "no-such-hushway"
        timeout 10000000 (serveBook testKeys root cfg (const (pure ())))
            `shouldReturn` Just (Left (EngineGaveUp EngineMissing))
        report <- syncReport root
        reportServing report `shouldBe` False
        case reportStatus report of
            SavedStatus v -> syncLink v `shouldBe` EngineLost EngineMissing
            other -> expectationFailure ("status: " <> show other)
    it "FR-SYN-009 shows where it listens while it runs, and leaves no status once asked to stop" $ withTempDir \root -> do
        initializeTestBook testPeer root
        cfg <- config =<< hushwayExecutable
        heard <- newIORef []
        done <- newEmptyMVar
        _ <-
            forkIO
                (serveBook testKeys root cfg (\v -> atomicModifyIORef' heard \vs -> (v : vs, ())) >>= putMVar done)
        online <- timeout 10000000 (waitOnline root)
        (syncAddress =<< online) `shouldSatisfy` maybe False (/= "127.0.0.1:0")
        serveBook testKeys root cfg (const (pure ())) `shouldReturn` Left AlreadyServing
        stopSync root `shouldReturn` Right True
        timeout 5000000 (readMVar done) `shouldReturn` Just (Right ())
        syncReport root `shouldReturn` SyncReport False NoStatus
        (map syncLink <$> readIORef heard) >>= (`shouldContain` [Online])
    where
        waitOnline root = do
            report <- syncReport root
            case reportStatus report of
                SavedStatus v | reportServing report, syncLink v == Online -> pure v
                _ -> threadDelay 50000 >> waitOnline root
