{- | ペアリングを通しで動かす（設計書 9.10.3、FR-MEM-001、AC-084）。

招待する端末と参加する端末を、別々の帳簿のフォルダと別々の鍵の置き場で、ビルドした hushway を介して
localhost でつなぐ。参加する端末の帳簿は、招待より前に取った複製（バックアップの復元に当たる）で、
まだ鍵を持たない。
-}
module Infrastructure.OpenBook.PeersSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Set (Set)
import Data.Time (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Book.CreateBook (createBook)
import Domain.Book.State (withOriginalErasure)
import Domain.Membership (MemberRole (..), PairingFailure (..), memberPeer)
import Domain.OriginalErasure (unconfirmedOriginalErasure)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Backup
    ( BackupReport (..)
    , Restored (..)
    , backupBook
    , restoreBook
    )
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.Engine (EngineConfig (..), EngineEvents (..), noSync, withEngine)
import Infrastructure.Ipc.Message (Discovery (..))
import Infrastructure.Membership
    ( ensurePeerKeys
    , membershipAuthenticator
    )
import Infrastructure.OpenBook
    ( OpenBook
    , openBook
    , openedPresence
    , openedState
    , openedTxHistory
    , runUseCase
    )
import Infrastructure.OpenBook.Peers
import Infrastructure.PairingLog
    ( pairingLogFile
    )
import Infrastructure.Store.Identity (loadIdentity)
import Query.NetworkPulse (Telemetry (..))
import Support.AppFixtures (createRequest)
import Support.ApprovalBook (ApprovalBook (..), phone, withApprovalBook)
import Support.Fixtures (expectJust)
import Support.Platform (hushwayExecutable, within)
import Support.Store (initializeTestBook, memoryKeyStore, otherPeer, testKeys, testPeer)
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = do
    inviterWritesLast
    pairing


{- | 招待した端末は、検証を終えて承認しても、参加した端末が確定を知らせるまで何も書かない（9.10.3）。
hushway を使わず、参加する端末の要求を直接渡す。
-}
inviterWritesLast :: Spec
inviterWritesLast = describe "FR-MEM-001 9.10.3 招待した端末の書込の順序" do
    it "writes no Tx, key envelope or pin before the joiner confirms, and all of them on commit" $
        withInvite \inviting writes session terms code -> do
            fresh <- memoryKeyStore
            let
                Id repository = termsBook terms
            (signing, exchange) <- ensurePeerKeys fresh repository otherPeer >>= either fail pure
            request <-
                pairRequest fresh otherPeer code signing exchange exporter >>= expectJust "a pair request"
            beforeAck <- filesUnder inviting
            admitted <- admitJoiner session terms (const (pure True)) exporter otherPeer request
            admittedJoin <- either (fail . show . fst) pure admitted
            BS.length (pendingResponse admittedJoin) `shouldSatisfy` (> 0)
            filesUnder inviting `shouldReturn` beforeAck
            readIORef writes `shouldReturn` []
            committed <- commitJoin admittedJoin >>= either (fail . show) pure
            let
                (_, _, members) = peerMembers committed
            map memberPeer members `shouldContain` [Id otherPeer]
            afterAck <- filesUnder inviting
            length afterAck `shouldSatisfy` (> length beforeAck)
            written <- readIORef writes
            filter (("trusted/" <> show otherPeer) `isInfixOf`) written `shouldSatisfy` (not . null)
    it "refuses a request whose key is not proven by its own signature, before asking for approval" $
        withInvite \inviting writes session terms code -> do
            fresh <- memoryKeyStore
            impostor <- memoryKeyStore
            let
                Id repository = termsBook terms
            (signing, exchange) <- ensurePeerKeys fresh repository otherPeer >>= either fail pure
            _ <- ensurePeerKeys impostor repository otherPeer >>= either fail pure
            -- 招待コードは知っているが、名乗る署名公開鍵の秘密鍵を持たない
            request <-
                pairRequest impostor otherPeer code signing exchange exporter >>= expectJust "a pair request"
            asked <- newIORef False
            admitted <-
                admitJoiner session terms (\_ -> writeIORef asked True >> pure True) exporter otherPeer request
            either (Just . fst) (const Nothing) admitted `shouldBe` Just PossessionMismatch
            readIORef asked `shouldReturn` False
            readIORef writes `shouldReturn` []
            filter ("trusted/" `isInfixOf`) <$> readIORef writes `shouldReturn` []
            loadIdentity inviting >>= either (fail . show) (const (pure ()))

    it "hands the record keys to the joiner, who opens the copy taken before the organization existed" $
        withTempDir \inviting -> withTempDir \parent -> do
            let
                joining = parent </> "book"
            initializeTestBook testPeer inviting
            opened <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
            (created, _) <-
                runUseCase opened (\env st -> createBook env st createRequest) >>= either (fail . show) pure
            copyDirectory inviting joining
            session <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
            (session', terms, code) <-
                issueInvite session "127.0.0.1:47439" Bookkeeper >>= either (fail . show) pure
            fresh0 <- memoryKeyStore
            keyWrites <- newIORef []
            let
                fresh =
                    fresh0 {
                        storeSecret = \name bytes ->
                            modifyIORef' keyWrites (name :) >> storeSecret fresh0 name bytes
                        }
                Id repository = termsBook terms
            (signing, exchange) <- ensurePeerKeys fresh repository otherPeer >>= either fail pure
            request <-
                pairRequest fresh otherPeer code signing exchange exporter >>= expectJust "a pair request"
            admitted <- admitJoiner session' terms (const (pure True)) exporter otherPeer request
            admittedJoin <- either (fail . show . fst) pure admitted
            accepted <-
                acceptPairResponse
                    fresh
                    otherPeer
                    joining
                    (termsBook terms)
                    code
                    testPeer
                    (pendingResponse admittedJoin)
            either (fail . show) (const (pure ())) accepted
            _ <- commitJoin admittedJoin >>= either (fail . show) pure
            joinedBook <- openBook fresh otherPeer (declaredUser "owner") joining >>= either (fail . show) pure
            length (openedTxHistory joinedBook) `shouldSatisfy` (> 0)
            openedState joinedBook `shouldBe` openedState created
            withTempDir \backups -> do
                now <- getCurrentTime
                report <- backupBook fresh joining otherPeer backups now >>= either (fail . show) pure
                restoreBook fresh (backupPath report) (backups </> "restored") otherPeer >>= \case
                    Right (RestoredVerified _) -> pure ()
                    other -> expectationFailure ("expected a verified restore, got " <> show other)

    it "hands the record keys to the joiner of a lineage book" $
        withApprovalBook \given -> withTempDir \parent -> do
            let
                joining = parent </> "book"
            copyDirectory (approvalRoot given) joining
            let
                session =
                    (approvalBook given) {openedPresence = Just (phone (approvalOwner given))}
            (session', terms, code) <-
                issueInvite session "127.0.0.1:47439" Bookkeeper >>= either (fail . show) pure
            fresh0 <- memoryKeyStore
            keyWrites <- newIORef []
            let
                fresh =
                    fresh0 {
                        storeSecret = \name bytes ->
                            modifyIORef' keyWrites (name :) >> storeSecret fresh0 name bytes
                        }
                Id repository = termsBook terms
            (signing, exchange) <- ensurePeerKeys fresh repository otherPeer >>= either fail pure
            request <-
                pairRequest fresh otherPeer code signing exchange exporter >>= expectJust "a pair request"
            admitted <- admitJoiner session' terms (const (pure True)) exporter otherPeer request
            admittedJoin <- either (fail . show . fst) pure admitted
            accepted <-
                acceptPairResponse
                    fresh
                    otherPeer
                    joining
                    (termsBook terms)
                    code
                    testPeer
                    (pendingResponse admittedJoin)
            either (fail . show) (const (pure ())) accepted
            filter ("record/" `isInfixOf`) <$> readIORef keyWrites >>= (`shouldSatisfy` (not . null))
            _ <- commitJoin admittedJoin >>= either (fail . show) pure
            joinedBook <- openBook fresh otherPeer (declaredUser "owner") joining >>= either (fail . show) pure
            -- 招待直後はまだ他端末の原本抹消証明の集合を確認していない。
            openedState joinedBook
                `shouldBe` withOriginalErasure unconfirmedOriginalErasure (openedState (approvalBook given))
    where
        exporter = BS.replicate 32 7


-- | 帳簿を作って招待を記録し、その後の鍵の置き場への書込を数える。
withInvite :: (FilePath -> IORef [String] -> OpenBook -> PairTerms -> InviteCode -> IO ()) -> IO ()
withInvite run =
    withTempDir \inviting -> do
        initializeTestBook testPeer inviting
        opened <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
        _ <- runUseCase opened (\env st -> createBook env st createRequest) >>= either (fail . show) pure
        writes <- newIORef []
        let
            recording =
                testKeys {
                    storeSecret = \name bytes -> modifyIORef' writes (name :) >> storeSecret testKeys name bytes
                    }
        session <- openBook recording testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
        (session', terms, code) <-
            issueInvite session "127.0.0.1:47439" Bookkeeper >>= either (fail . show) pure
        -- 招待の記録（組織の作成を含む）までの書込は数えない
        writeIORef writes []
        run inviting writes session' terms code


-- | フォルダの下のファイル（相対パス）。
filesUnder :: FilePath -> IO [FilePath]
filesUnder root = go ""
    where
        go dir = do
            names <- listDirectory (root </> dir)
            concat
                <$> traverse
                    ( \name -> do
                        let
                            path = dir </> name
                        isDir <- doesDirectoryExist (root </> path)
                        if isDir then go path else pure [path]
                    )
                    names


pairing :: Spec
-- 例が同じ待受のポート（47431〜47433）を使うので、続けて実行する
pairing = describe "FR-MEM-001 AC-084 ペアリング（9.10.3）" $ sequential $ within 180 $ do
    it
        "a new device joins from a copy of the folder taken before the organization existed, holding no key yet"
        $ pairsWith copyDirectory
    it "BK5 a new device joins from a backup restored before it held any key" $
        pairsWith \inviting joining -> withTempDir \backups -> do
            now <- getCurrentTime
            report <- backupBook testKeys inviting testPeer backups now >>= either (fail . show) pure
            fresh <- memoryKeyStore
            restoreBook fresh (backupPath report) joining otherPeer >>= either (fail . show) (const (pure ()))
    it "9.10.3 a declined fingerprint is logged on the inviting device by its reason, and nothing joins" $
        withTempDir \inviting -> withTempDir \parent -> do
            let
                joining = parent </> "book"
            exe <- hushwayExecutable
            initializeTestBook testPeer inviting
            opened <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
            _ <-
                runUseCase opened (\env st -> createBook env st createRequest) >>= either (fail . show) pure
            copyDirectory inviting joining
            session <- openBook testKeys testPeer (declaredUser "owner") inviting >>= either (fail . show) pure
            listen <- expectJust "the listen address" (parsePeerAddress "127.0.0.1:47433")
            codeVar <- newEmptyMVar
            invited <- newEmptyMVar
            _ <-
                forkIO do
                    result <-
                        inviteAndWait
                            exe
                            session
                            listen
                            "127.0.0.1:47433"
                            Bookkeeper
                            Nothing
                            (putMVar codeVar . Right)
                            (const (pure False))
                    _ <- tryPutMVar codeVar (Left (either show (const "no code") result))
                    putMVar invited result
            code <- takeMVar codeVar >>= either fail pure
            invite <- expectJust "a readable invite code" (decodeInviteCode code)
            fresh <- memoryKeyStore
            joined <- timeout 60000000 (joinWithInvite exe fresh otherPeer joining invite (const (pure ())))
            fmap (either (const False) (const True)) joined `shouldNotBe` Just True
            _ <- timeout 30000000 (takeMVar invited)
            logged <- T.lines . TE.decodeUtf8 <$> BS.readFile (pairingLogFile inviting)
            filter (T.isInfixOf "FingerprintDeclined") logged `shouldSatisfy` (not . null)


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
                        Nothing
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
        -- 参加した端末のバックアップを、その端末の鍵で中身まで確かめて復元できる（9.14.2）
        withTempDir \backups -> do
            now <- getCurrentTime
            report <- backupBook fresh joining otherPeer backups now >>= either (fail . show) pure
            restoreBook fresh (backupPath report) (backups </> "restored") otherPeer >>= \case
                Right (RestoredVerified _) -> pure ()
                other -> expectationFailure ("expected a verified restore, got " <> show other)
        -- 複製がまだ組織・自分の登録より前でも、同期の認証で互いを認証できる（9.10.2。でなければ追いつけない）
        heard <- newChan
        let
            engine keys peer root listenAt dial =
                EngineConfig exe peer listenAt dial (membershipAuthenticator keys root peer) NoDiscovery noSync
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
