{- | ペアリングを通しで動かす（設計書 9.10.3、FR-MEM-001、AC-084）。

招待する端末と参加する端末を、別々の帳簿のフォルダと別々の鍵の置き場で、ビルドした hushway を介して
localhost でつなぐ。参加する端末の帳簿は、招待より前に取った複製（バックアップの復元に当たる）で、
まだ鍵を持たない。
-}
module Infrastructure.OpenBook.PeersSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Data.Foldable (for_)
import Data.Set (Set)
import Data.Time (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Domain.Membership (MemberRole (..))
import Domain.Shared.Actor (declaredUser)
import Infrastructure.Backup (BackupReport (..), backupBook, restoreBook)
import Infrastructure.Engine (EngineConfig (..), EngineEvents (..), noSync, withEngine)
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.OpenBook (openBook, runUseCase)
import Infrastructure.OpenBook.Peers
import Query.NetworkPulse (Telemetry (..))
import Support.AppFixtures (createRequest)
import Support.Fixtures (expectJust)
import Support.Platform (hushwayExecutable, within)
import Support.Store (initializeTestBook, memoryKeyStore, otherPeer, testKeys, testPeer)
import Support.TempDir (withTempDir)


-- | 帳簿のフォルダを丸ごと写す（9.14.2 の「帳簿のディレクトリのコピーも有効な複製」）。
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    for_ names \name -> do
        directory <- doesDirectoryExist (from </> name)
        if directory then copyTree (from </> name) (to </> name) else copyFile (from </> name) (to </> name)


spec :: Spec
spec = describe "FR-MEM-001 AC-084 ペアリング（9.10.3）" $ within 180 $ do
    it
        "a new device joins from a copy of the folder taken before the organization existed, holding no key yet"
        $ pairsWith \inviting joining -> copyTree inviting joining
    it "BK5 a new device joins from a backup restored before it held any key" $
        pairsWith \inviting joining -> withTempDir \backups -> do
            now <- getCurrentTime
            report <- backupBook testKeys inviting testPeer False backups now >>= either (fail . show) pure
            fresh <- memoryKeyStore
            restoreBook fresh (backupPath report) joining otherPeer >>= either (fail . show) (const (pure ()))


{- | 帳簿を作ってから複製を取り（組織はまだなく、最初の招待で作られる）、招待と参加を通しで行う。
参加する端末は、鍵を一つも持たない新しい鍵の置き場から始める。
-}
pairsWith :: (FilePath -> FilePath -> IO ()) -> Expectation
pairsWith copyBook =
    withTempDir \inviting -> withTempDir \parent -> do
        let
            joining = parent </> "book"
        exe <- hushwayExecutable
        initializeTestBook testPeer inviting
        opened <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
        _ <- runUseCase opened (\env st -> createBook env st createRequest) >>= either (fail . show) pure
        copyBook inviting joining
        session <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
        listen <- expectJust "the listen address" (parsePeerAddress "127.0.0.1:47431")
        codeVar <- newEmptyMVar
        invited <- newEmptyMVar
        _ <-
            forkIO do
                result <-
                    inviteAndWait
                        exe
                        session
                        listen
                        "127.0.0.1:47431"
                        Bookkeeper
                        (putMVar codeVar . Right)
                        (const (pure True))
                -- 招待コードを出す前に失敗したら、その理由で待ちを解く
                _ <- tryPutMVar codeVar (Left (either show (const "no code") result))
                putMVar invited result
        code <- takeMVar codeVar >>= either fail pure
        invite <- expectJust "a readable invite code" (decodeInviteCode code)
        fresh <- memoryKeyStore
        joined <- timeout 60000000 (joinWithInvite exe fresh otherPeer joining invite (const (pure ())))
        inviter <- timeout 60000000 (takeMVar invited)
        fmap (either (Left . show) (const (Right ()))) inviter `shouldBe` Just (Right ())
        fmap (either (Left . show) (const (Right ()))) joined `shouldBe` Just (Right ())
        -- 参加した端末は、受け取った鍵で自分の複製を開ける
        openBook fresh otherPeer (declaredUser "owner") joining
            >>= either (expectationFailure . show) (const (pure ()))
        -- 複製がまだ組織・自分の登録より前でも、同期の認証で互いを認証できる（9.10.2。でなければ追いつけない）
        heard <- newChan
        let
            engine keys peer root listenAt dial =
                EngineConfig exe peer listenAt dial (membershipAuthenticator keys root peer) BS.empty noSync
            watch = EngineEvents (writeChan heard) (\_ -> pure ())
        inviterAt <- expectJust "the inviter's sync address" (parsePeerAddress "127.0.0.1:47432")
        joinerAt <- expectJust "the joiner's sync address" (parsePeerAddress "127.0.0.1:0")
        authenticated <-
            withEngine (engine testKeys testPeer inviting inviterAt []) watch \_ ->
                withEngine (engine fresh otherPeer joining joinerAt [inviterAt]) watch \_ ->
                    timeout 30000000 (bothAuthenticated heard Set.empty)
        authenticated `shouldBe` Just ()


-- | 双方が相手を認証したと知らせるまで待つ。拒否されたら、その理由で落ちる。
bothAuthenticated :: Chan Telemetry -> Set UUID -> IO ()
bothAuthenticated heard seen
    | seen == Set.fromList [testPeer, otherPeer] = pure ()
    | otherwise =
        readChan heard >>= \case
            Authenticated _ peer -> bothAuthenticated heard (Set.insert peer seen)
            AuthRejected _ reason -> expectationFailure ("authentication refused: " <> show reason)
            _ -> bothAuthenticated heard seen
