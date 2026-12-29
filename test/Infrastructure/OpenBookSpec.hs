-- | 開いている帳簿：ユースケースの実行と Canonical Store への保存（NFR-REL-001, E-STO-002）。
module Infrastructure.OpenBookSpec (spec) where

import Data.Foldable (toList, traverse_)
import Data.UUID.Types (fromWords)
import System.Directory (listDirectory, removeFile)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed)
import Application.Command.Error (AppError (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book
    ( TxHeader (..)
    , TxLink (..)
    , bookIdentity
    , bookLedger
    , emptyBookState
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.KeyRing (Desk (..))
import Infrastructure.OpenBook
import Infrastructure.Store.Identity (saveIdentityWithOrganization)
import Infrastructure.Store.Manifest (saveManifest, saveSeen, seenFile)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx (StoredBook (..), loadBook, stxObject)
import Query.NetworkPulse (TrustCheck (..))
import Support.AppFixtures (createRequest, dummyPeer, purchase)
import Support.Fixtures (expectJust)
import Support.Lineage (Made (..), making)
import Support.Store (initializeTestBook, memoryKeyStore, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Ledger.Journal qualified as Journal


opened :: FilePath -> IO OpenBook
opened root = do
    initializeTestBook testPeer root
    openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure


ran :: IO (Either Failure (OpenBook, r)) -> IO OpenBook
ran action = action >>= either (fail . ("expected a saved use case, got " <>) . show) (pure . fst)


spec :: Spec
spec = describe "OpenBook" $ do
    it "opens a folder without transactions as a book not yet created" $ withTempDir \root -> do
        s <- opened root
        (openedTips s, openedDiverged s) `shouldBe` ([], False)
        openedState s `shouldBe` emptyBookState
    it "NFR-REL-001 saves each committed use case and reads the same book back after reopening" $ withTempDir \root -> do
        created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
        recorded <- ran (runUseCase created \env st -> recordTransaction env st purchase)
        length (Journal.findPostedEntries (bookLedger (openedState recorded))) `shouldBe` 1
        reopened <- opened root
        openedState reopened `shouldBe` openedState recorded
        openedTips reopened `shouldBe` openedTips recorded
        storedTxCount root `shouldReturn` 2
    it "NFR-REL-001 writes nothing when the use case refuses" $ withTempDir \root -> do
        s <- opened root
        result <- runUseCase s \_ _ -> Left NothingToRecord :: Either AppError (Committed ())
        either Just (const Nothing) result `shouldBe` Just (Refused NothingToRecord)
        storedTxCount root `shouldReturn` 0
    it "E-STO-002 refuses to save over a book another session changed since it was opened" $ withTempDir \root -> do
        first <- opened root
        second <- opened root
        _ <- ran (runUseCase first \env st -> createBook env st createRequest)
        result <- runUseCase second \env st -> createBook env st createRequest
        case result of
            Left (NotSaved (Stale [] [_])) -> pure ()
            other -> expectationFailure ("expected a stale write, got " <> show (either Just (const Nothing) other))
        storedTxCount root `shouldReturn` 1
    describe "12.4 NFR-PRF-006 読み直さない追記" $ do
        it "keeps the same book in the session as reading it back after several saves" $ withTempDir \root -> do
            created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
            once <- ran (runUseCase created \env st -> recordTransaction env st purchase)
            twice <- ran (runUseCase once \env st -> recordTransaction env st purchase)
            thrice <- ran (runUseCase twice \env st -> recordTransaction env st purchase)
            fresh <- loadBook testKeys root testPeer >>= either (fail . show) pure
            let
                known = openedStored thrice
                essence b = (storedTxs b, storedLineage b, storedState b, storedManifest b, storedSeen b, storedReport b)
            Map.size (storedTxs fresh) `shouldBe` 4
            essence known `shouldBe` essence fresh
            storedSnapshot known `shouldBe` storedSnapshot fresh
            openedState thrice `shouldBe` storedState fresh
        it
            "E-STO-002 9.5.1 decides again on the transactions another session added, and saves the same decision after them"
            $ withTempDir \root -> do
                created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
                -- 取引先を先に登録しておく（なければ、後の記録は同じ名前の取引先をもう登録しないので、確定する内容が変わる）
                known <- ran (runUseCase created \env st -> recordTransaction env st purchase)
                other <- opened root
                first <- ran (runUseCase known \env st -> recordTransaction env st purchase)
                second <- ran (runUseCase other \env st -> recordTransaction env st purchase)
                storedTxCount root `shouldReturn` 4
                length (Journal.findPostedEntries (bookLedger (openedState second))) `shouldBe` 3
                [txLink h | (h, _) <- openedTxHistory second, txId h `elem` openedTips second]
                    `shouldBe` [Follows tip | tip <- openedTips first]
        it "E-STO-002 9.5.1 does not save a decision that changed after another session's transactions" $ withTempDir \root -> do
            created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
            other <- opened root
            _ <- ran (runUseCase created \env st -> recordTransaction env st purchase)
            let
                entries = length . Journal.findPostedEntries . bookLedger
                -- 見ていた件数を摘要に書く：別の記録が入ると、確定する内容が変わる
                counting env st = recordTransaction env st (purchase {rtDescription = T.show (entries st :: Int)})
            result <- runUseCase other counting
            case result of
                Left (NotSaved (Stale [_] [_])) -> pure ()
                stale -> expectationFailure ("expected a stale write, got " <> show (either Just (const Nothing) stale))
            storedTxCount root `shouldReturn` 2
        it "reads the book again when the files changed without moving the tips, and then saves" $
            withTempDir \root -> do
                created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
                -- ほかのプロセスが同じ内容の Manifest を書き直した（暗号文は変わる）のに当たる。末端は変わらない
                stored <- loadBook testKeys root testPeer >>= either (fail . show) pure
                (manifest, _) <- expectJust "the manifest" (storedManifest stored)
                book <- expectJust "the book" (storedBookId stored)
                _ <-
                    saveManifest testKeys root book (fromWords 0x01900000 0x00007000 0x80000000 0x00000001) manifest
                rewritten <- loadBook testKeys root testPeer >>= either (fail . show) pure
                storedSnapshot rewritten `shouldNotBe` storedSnapshot (openedStored created)
                saved <- ran (runUseCase created \env st -> recordTransaction env st purchase)
                storedTxCount root `shouldReturn` 2
                fresh <- loadBook testKeys root testPeer >>= either (fail . show) pure
                storedState fresh `shouldBe` openedState saved
                storedSnapshot (openedStored saved) `shouldBe` storedSnapshot fresh
    describe "9.4.2 9.4.3 右下に流す正本の確認" $ do
        let
            twoTxs root = do
                created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
                ran (runUseCase created \env st -> recordTransaction env st purchase)
        it "a book without transactions reports no checks" $ withTempDir \root ->
            openedChecks <$> opened root `shouldReturn` []
        it "reports what was verified on opening" $ withTempDir \root -> do
            _ <- twoTxs root
            openedChecks <$> opened root
                `shouldReturn` [ChainVerified 2, SignaturesVerified 2, ManifestMatched 2 1, NoRollback]
        it "reports each save with the new manifest number and the start of its TxDigest" $ withTempDir \root -> do
            recorded <- twoTxs root
            case openedChecks recorded of
                [TxSealed 2 digest] -> T.length digest `shouldBe` 12
                other -> expectationFailure ("expected one sealed tx, got " <> show other)
        it "FR-SYN-007 reports a suspected rollback instead of claiming none" $ withTempDir \root -> do
            _ <- twoTxs root
            saveSeen root (Map.fromList [(testPeer, 9)])
            openedChecks <$> opened root
                `shouldReturn` [ChainVerified 2, SignaturesVerified 2, ManifestMatched 2 1, RollbackSuspected 2 9]
        it "FR-SYN-007 does not claim no rollback when the record of seen manifests is unreadable" $ withTempDir \root -> do
            _ <- twoTxs root
            BS.writeFile (seenFile root) "broken = ["
            checks <- openedChecks <$> opened root
            checks `shouldSatisfy` elem RollbackUndetectable
            checks `shouldSatisfy` notElem NoRollback
        it "9.4.2 reports a mismatch with the manifest instead of a verified chain" $ withTempDir \root -> do
            recorded <- twoTxs root
            stored <- loadBook testKeys root testPeer >>= either (fail . show) pure
            -- 保存オブジェクトの列挙順は Tx の順序と無関係。親を残し、末端だけを欠落させる。
            case openedTips recorded of
                [tip] | Just tx <- Map.lookup tip (storedTxs stored) -> do
                    removeFile (objectPath root (stxObject tx))
                    reopened <- opened root
                    reportProblems (openedReport reopened) `shouldContain` [TipMissing tip]
                    let
                        checks = openedChecks reopened
                    [c | c@(IntegrityBroken _) <- checks] `shouldSatisfy` (not . null)
                    [c | c@(ChainVerified _) <- checks] `shouldBe` []
                tips -> expectationFailure ("expected one stored tip, got " <> show tips)

    describe "eyrie の記録の器" $ do
        it "FR-EYR-036 記録で作った帳簿を開くと、Chronicle と注意が器に入る" $ making \made -> do
            let
                root = takeDirectory (folder made)
                Id peerRaw = dummyPeer
            saveIdentityWithOrganization root (deskBook (desk made)) (Just (organization made))
            book <-
                openBook (deskStore (desk made)) peerRaw (declaredUser "owner") root >>= either (fail . show) pure
            chronicle <- expectJust "Chronicle" (openedChronicle book)
            bookIdentity (chronicled chronicle) `shouldBe` bookIdentity (created made)
            map snd (transcript chronicle) `shouldBe` [toList (createdEvents made)]
            openedNotices book `shouldBe` []
            openedChecks book `shouldSatisfy` notElem ControlUnconfirmedFound
        it "FR-EYR-036 記録のない帳簿では器は空で、今までどおり開く" $ withTempDir \root -> do
            book <- opened root
            openedChronicle book `shouldBe` Nothing
            openedNotices book `shouldBe` []

        it "FR-EYR-036 記録が壊れていれば、今の保存に落とさず失敗する" $ making \made -> do
            let
                root = takeDirectory (folder made)
                Id peerRaw = dummyPeer
            saveIdentityWithOrganization root (deskBook (desk made)) (Just (organization made))
            names <- listDirectory (folder made </> "commits")
            names `shouldSatisfy` (not . null)
            traverse_ (\name -> BS.writeFile (folder made </> "commits" </> name) "broken") names
            result <- openBook (deskStore (desk made)) peerRaw (declaredUser "owner") root
            either (const True) (const False) result `shouldBe` True
        it "FR-EYR-036 鍵がなければ、今の保存に落とさず失敗する" $ making \made -> do
            let
                root = takeDirectory (folder made)
                Id peerRaw = dummyPeer
            saveIdentityWithOrganization root (deskBook (desk made)) (Just (organization made))
            empty <- memoryKeyStore
            result <- openBook empty peerRaw (declaredUser "owner") root
            either (const True) (const False) result `shouldBe` True
        it "FR-EYR-036 記録だけがあり識別がなければ失敗する" $ making \made -> do
            let
                root = takeDirectory (folder made)
                Id peerRaw = dummyPeer
            result <- openBook (deskStore (desk made)) peerRaw (declaredUser "owner") root
            either (const True) (const False) result `shouldBe` True
        it "FR-EYR-036 準備して作った帳簿は記録に書かれ、開き直しても同じ" $ withTempDir \root -> do
            keys <- memoryKeyStore
            blank <- openBook keys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            code <- newRecoveryCode
            prepared <- prepareBook blank code >>= either (fail . show) pure
            created <- ran (runUseCase prepared \env st -> createBook env st createRequest)
            recorded <- ran (runUseCase created \env st -> recordTransaction env st purchase)
            chronicle <- expectJust "Chronicle" (openedChronicle recorded)
            length (transcript chronicle) `shouldBe` 2
            reopened <- openBook keys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            openedState reopened `shouldBe` openedState recorded
            length (Journal.findPostedEntries (bookLedger (openedState reopened))) `shouldBe` 1
        it "FR-EYR-036 組織のある識別だけがあり記録も今の保存もなければ失敗する" $ making \made ->
            withTempDir \root -> do
                saveIdentityWithOrganization root (deskBook (desk made)) (Just (organization made))
                result <- openBook (deskStore (desk made)) testPeer (declaredUser "owner") root
                either (const True) (const False) result `shouldBe` True
