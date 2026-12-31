-- | バックアップと復元（設計書 9.14、NFR-BKP-001〜005、AC-091）。Git を使わない。
module Infrastructure.BackupSpec (spec) where

import Control.Exception (IOException, try)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory
    ( createDirectory
    , createFileLink
    , doesDirectoryExist
    , getPermissions
    , listDirectory
    , removeDirectoryRecursive
    , removeFile
    , renameFile
    , setOwnerWritable
    , setPermissions
    , writable
    )
import System.FilePath (takeFileName, (</>))
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (bookMembership)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Backup
import Infrastructure.Backup.Catalog
    ( Catalog (..)
    , encodeCatalog
    , encodeSummary
    , parseBackup
    , tipsOf
    )
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeySlot (DataKey), KeyStore, writeKey)
import Infrastructure.Membership (signingEpoch)
import Infrastructure.OpenBook (BookCheck (..), checkBook, openedState, openedTxHistory)
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Layout (StoreReason (..))
import Infrastructure.Store.Object (objectFiles, sealVerified)
import Infrastructure.Store.Pack (encodePack, packFiles, packLoose, packPath)
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), loadBook)
import Query.OriginalPlacesView (OriginalPlacesView (..), originalPlaces)
import Support.ApprovalBook (ApprovalBook (..), openWith, withApprovalBook)
import Support.Fixtures (expectRight)
import Support.History
import Support.Store (memoryKeyStore, otherPeer, saveHistory, testKeys, testPeer)
import Support.TempDir (copyDirectory, withTempDir)


now :: UTCTime
now = UTCTime (fromGregorian 2027 3 1) 32400


-- | 帳簿とそのバックアップ。組み立て（Tx ごとの追記）が重いので、spec 全体で一度だけ作る（設計書 13.17）。
data Built = Built {
    builtHistory :: History
    , builtReport :: BackupReport
    }


buildOnce :: ActionWith Built -> IO ()
buildOnce run = withTempDir \book -> withTempDir \dest -> do
    h <- richHistory
    saveHistory book h
    report <- backupBook testKeys book testPeer dest now >>= either (fail . show) pure
    run (Built h report)


{- | 共有のバックアップを、このテストだけの一時ディレクトリへ写して渡す（壊すテストが他に影響しない）。
復元先の親は、別の空の一時ディレクトリ。
-}
withBackup :: (History -> FilePath -> FilePath -> IO ()) -> Built -> IO ()
withBackup body built = withTempDir \copies -> withTempDir \parent -> do
    let
        shared = backupPath (builtReport built)
        backup = copies </> takeFileName shared
    copyDirectory shared backup
    body (builtHistory built) backup parent


-- | 目録とオブジェクトはそのままに、暗号化した要約（末端と件数）だけを変えて封じ直す。
summarise :: KeyStore -> FilePath -> History -> (Catalog -> Catalog) -> IO ()
summarise keys backup h alter = do
    (body, catalog, _) <-
        expectRight "the catalog" . parseBackup =<< BS.readFile (backupManifestFile backup)
    stored <- expectRight "the book" =<< loadBook keys backup testPeer
    let
        repository = catalogRepository catalog
        summary = alter catalog {catalogTips = tipsOf stored, catalogTxCount = length (historyTxs h)}
    epoch <- signingEpoch keys backup testPeer repository (bookMembership (historyState h))
    sealed <-
        expectRight "the summary"
            =<< sealVerified
                keys
                testPeer
                otherPeer
                repository
                "BackupSummary"
                (plainBody (encodeSummary testPeer epoch body summary))
    BS.writeFile (backupManifestFile backup) . LBS.toStrict . Aeson.encode $
        Aeson.object
            [ "catalog" Aeson..= body
            , "sealed" Aeson..= TE.decodeLatin1 (convertToBase Base16 (LBS.toStrict sealed))
            ]


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)


spec :: Spec
spec = aroundAll buildOnce $ do
    describe "BK1 AC-091 NFR-BKP-001 NFR-BKP-003 NFR-BKP-004 Git なしのバックアップと復元" $ do
        it
            "AC-050 AC-051 AC-052 restores the book on a new device, replays it and confirms it matches the book at backup time"
            $ withBackup \h backup parent -> do
                result <- restoreBook testKeys backup (parent </> "restored") otherPeer
                case result of
                    Right (RestoredVerified r) -> do
                        restoredBackupAt r `shouldBe` now
                        restoredOriginals r `shouldBe` originalPlaces (historyState h)
                        restoredTxCount r `shouldBe` length (historyTxs h)
                        -- 新しい端末にはまだ自分の Manifest がない：Tx は次の書込で Manifest に含める
                        length (reportPending (restoredReport r)) `shouldBe` length (historyTxs h)
                        stored <- loadBook testKeys (parent </> "restored") otherPeer >>= either (fail . show) pure
                        storedState stored `shouldBe` historyState h
                    other -> expectationFailure (show other)
        it "verifies a backup without any key, and the backup holds no device-local data" $
            withBackup \h backup _ -> do
                verifyBackup backup `returnsSatisfying` either (const False) (> 0)
                doesDirectoryExist (backup </> ".owl") `shouldReturn` False
                (length <$> objectFiles backup) `shouldReturn` length (historyTxs h)
        it
            "NFR-BKP-002 writes a plaintext catalog with ids and hashes only, and counts the originals left out"
            $ \built -> do
                let
                    h = builtHistory built
                    report = builtReport built
                backupOriginals report `shouldBe` originalPlaces (historyState h)
                originalCount (backupOriginals report) `shouldSatisfy` (> 0)
                catalog <- Aeson.decodeStrict <$> BS.readFile (backupManifestFile (backupPath report))
                case catalog of
                    Just (Aeson.Object o) ->
                        KeyMap.keys o
                            `shouldMatchList` ["catalog", "sealed"]
                    _ -> expectationFailure "no catalog"
        for_
            [ ("the number of transactions", \c -> c {catalogTxCount = catalogTxCount c + 1})
            , ("the tips", \c -> c {catalogTips = mempty})
            ]
            \(what, alter) ->
                it ("BK1 NFR-BKP-004 does not place a book when only " <> what <> " differ") $
                    withBackup \h backup parent -> do
                        summarise testKeys backup h alter
                        restoreBook testKeys backup (parent </> "restored") otherPeer `returnsSatisfying` \case
                            Left (RestoredDiffers _ _) -> True
                            _ -> False
                        listDirectory parent `shouldReturn` []
        it "BK1 NFR-BKP-004 places the book when the rewritten summary still agrees" $
            withBackup \h backup parent -> do
                summarise testKeys backup h id
                restoreBook testKeys backup (parent </> "restored") otherPeer
                    `returnsSatisfying` either (const False) (const True)

    describe "BK5 9.14.2・9.10.3 参加する前の新しい端末への復元（鍵はまだない）" $ do
        it "places the copy after checking the catalog and hashes, leaving the content check to joining" $
            withBackup \h backup parent -> do
                fresh <- memoryKeyStore
                result <- restoreBook fresh backup (parent </> "copy") otherPeer
                result `shouldBe` Right (RestoredAwaitingKeys (parent </> "copy") (length (historyTxs h)) now)
                loadIdentity (parent </> "copy") `returnsSatisfying` either (const False) (/= Nothing)
                (length <$> objectFiles (parent </> "copy")) `shouldReturn` length (historyTxs h)
        it "still refuses an altered backup when the device holds no key" $
            withBackup \_ backup parent -> do
                files <- map snd <$> objectFiles backup
                case files of
                    f : _ -> do
                        BS.appendFile f "x"
                        fresh <- memoryKeyStore
                        restoreBook fresh backup (parent </> "copy") otherPeer
                            `returnsSatisfying` either (const True) (const False)
                        doesDirectoryExist (parent </> "copy") `shouldReturn` False
                    [] -> expectationFailure "no objects"
        it "reads the content when the device holds the key (a member restoring its own book)" $
            withBackup \_ backup parent ->
                restoreBook testKeys backup (parent </> "restored") otherPeer `returnsSatisfying` \case
                    Right (RestoredVerified _) -> True
                    _ -> False

    describe "BK2 NFR-BKP-005 既存のものを上書きしない" $ do
        it "refuses to restore into a folder that is not empty and leaves it as it was" $
            withBackup \_ backup parent -> do
                createDirectory (parent </> "busy")
                BS.writeFile (parent </> "busy" </> "keep.txt") "mine"
                restoreBook testKeys backup (parent </> "busy") otherPeer
                    `shouldReturn` Left (TargetExists (parent </> "busy"))
                listDirectory (parent </> "busy") `shouldReturn` ["keep.txt"]
        it "restores into an existing empty folder" $
            withBackup \_ backup parent -> do
                createDirectory (parent </> "empty")
                restoreBook testKeys backup (parent </> "empty") otherPeer `returnsSatisfying` \case
                    Right (RestoredVerified _) -> True
                    _ -> False
        it "restores files that can be written from a read-only backup" $
            withBackup \h backup parent -> do
                protected <- map snd <$> objectFiles backup
                length protected `shouldBe` length (historyTxs h)
                for_ (identityFile backup : protected) \file ->
                    getPermissions file >>= setPermissions file . setOwnerWritable False
                restoreBook testKeys backup (parent </> "restored") otherPeer
                    `returnsSatisfying` either (const False) (const True)
                restored <- map snd <$> objectFiles (parent </> "restored")
                length restored `shouldBe` length (historyTxs h)
                writables <-
                    traverse (fmap writable . getPermissions) (identityFile (parent </> "restored") : restored)
                writables `shouldSatisfy` and
        it "refuses to write a second backup with the same name" $
            \_ -> withTempDir \book -> withTempDir \dest -> do
                saveHistory book =<< closingHistory
                _ <- backupBook testKeys book testPeer dest now >>= either (fail . show) pure
                backupBook testKeys book testPeer dest now `returnsSatisfying` \case
                    Left (TargetExists _) -> True
                    _ -> False

        it "keeps a working folder it did not make, refusing instead of deleting it" $
            withBackup \_ backup parent -> do
                let
                    staging = parent </> "restored.restoring"
                createDirectory staging
                BS.writeFile (staging </> "keep.txt") "mine"
                restoreBook testKeys backup (parent </> "restored") otherPeer
                    `shouldReturn` Left (TargetExists staging)
                listDirectory staging `shouldReturn` ["keep.txt"]
                doesDirectoryExist (parent </> "restored") `shouldReturn` False
        it "removes only its own working folder when the content check fails, creating no book" $
            withBackup \_ backup parent -> do
                identity <- loadIdentity backup
                case identity of
                    Right (Just (Id repository)) -> do
                        -- 違うデータ鍵を持つ端末：鍵はあるが、中身を読めない
                        wrong <- memoryKeyStore
                        _ <- writeKey wrong repository otherPeer (DataKey 1) (BA.pack (replicate 32 7))
                        restoreBook wrong backup (parent </> "restored") otherPeer `returnsSatisfying` \case
                            Left (RestoredUnreadable _) -> True
                            _ -> False
                        listDirectory parent `shouldReturn` []
                    other -> expectationFailure ("no book identity: " <> show other)

    describe "BK3 NFR-BKP-004 壊れたバックアップを復元しない" $ do
        let
            damaged
                :: (FilePath -> FilePath -> IO ())
                -> (FilePath -> FilePath -> [BackupDamage] -> Bool)
                -> Built
                -> IO ()
            damaged change check = withBackup \_ backup parent -> do
                files <- map snd <$> objectFiles backup
                case files of
                    f : _ -> do
                        change backup f
                        verifyBackup backup `returnsSatisfying` \case
                            Left (BackupDamaged ds) -> check backup f ds
                            _ -> False
                        restoreBook testKeys backup (parent </> "restored") otherPeer
                            `returnsSatisfying` either (const True) (const False)
                        doesDirectoryExist (parent </> "restored") `shouldReturn` False
                    [] -> expectationFailure "no objects"
        it "AC-056 detects an altered object" $
            damaged (\_ f -> BS.appendFile f "x") \_ f ds -> AlteredFile f `elem` ds
        it "detects a missing object" $
            damaged (\_ f -> removeFile f) \_ f ds -> MissingFile f `elem` ds
        it "detects an object that is not in the catalog" $
            damaged (\_ f -> BS.readFile f >>= BS.writeFile (f <> "x.owl")) \_ f ds -> UnlistedFile (f <> "x.owl") `elem` ds
        it "does not follow a link that replaces an object, even to identical bytes outside the backup" $
            withBackup \_ backup parent -> do
                files <- map snd <$> objectFiles backup
                case files of
                    f : _ -> do
                        let
                            outside = parent </> "outside.owl"
                        renameFile f outside
                        made <- try @IOException (createFileLink outside f)
                        case made of
                            -- Windows で権限がなくリンクを作れない環境
                            Left _ -> pendingWith "cannot create a symbolic link here"
                            Right () -> do
                                verifyBackup backup `returnsSatisfying` \case
                                    Left (BackupDamaged ds) -> LinkedFile f `elem` ds
                                    _ -> False
                                restoreBook testKeys backup (parent </> "restored") otherPeer
                                    `returnsSatisfying` either (const True) (const False)
                    [] -> expectationFailure "no objects"
        it "NFR-BKP-004 names a missing catalog instead of showing the OS error" $
            \_ -> withTempDir \dir ->
                verifyBackup dir `shouldReturn` Left (NotABackup dir BackupManifestMissing)
        it "refuses a folder without a catalog" $
            withBackup \_ backup parent -> do
                removeFile (backupManifestFile backup)
                restoreBook testKeys backup (parent </> "restored") otherPeer `returnsSatisfying` \case
                    Left (NotABackup _ _) -> True
                    _ -> False

    describe "9.5.4 9.14 Pack にまとめた帳簿のバックアップ" $ do
        let
            withPacked body = \_ -> withTempDir \book -> withTempDir \dest -> do
                h <- closingHistory
                saveHistory book h
                -- 一部はばらのまま、残りは Pack の中
                _ <- packLoose 2 book
                report <- expectRight "a backup" =<< backupBook testKeys book testPeer dest now
                body h (backupPath report) dest
            packOf backup =
                packFiles backup >>= \case
                    p : _ -> pure p
                    [] -> fail "no pack in the backup"
            refused backup dest check = do
                verifyBackup backup `returnsSatisfying` \case
                    Left (BackupDamaged ds) -> check ds
                    _ -> False
                restoreBook testKeys backup (dest </> "restored") otherPeer
                    `returnsSatisfying` either (const True) (const False)
        it "AC-050 AC-051 restores a packed book and confirms that it matches" $ withPacked \h backup dest -> do
            restoreBook testKeys backup (dest </> "restored") otherPeer >>= \case
                Right (RestoredVerified r) -> do
                    restoredTxCount r `shouldBe` length (historyTxs h)
                other -> expectationFailure (show other)
            packFiles (dest </> "restored") >>= (`shouldSatisfy` (not . null))
            stored <- expectRight "the book" =<< loadBook testKeys (dest </> "restored") otherPeer
            storedState stored `shouldBe` historyState h
        it "AC-056 detects an altered object inside a pack" $ withPacked \_ backup dest -> do
            pack <- packOf backup
            bytes <- BS.readFile pack
            BS.writeFile pack (BS.init bytes <> BS.singleton (BS.last bytes + 1))
            refused backup dest (AlteredFile pack `elem`)
        it "detects a pack that is cut short, and a missing one" $ withPacked \_ backup dest -> do
            pack <- packOf backup
            bytes <- BS.readFile pack
            BS.writeFile pack (BS.init bytes)
            refused backup dest (AlteredFile pack `elem`)
            removeFile pack
            refused backup dest (any \case MissingFile _ -> True; _ -> False)
        it "detects a pack that holds an object the catalog does not list" $ withPacked \_ backup dest -> do
            let
                extra = packPath backup UUID.nil
            LBS.writeFile extra (encodePack ((UUID.nil, "x") :| []))
            refused backup dest (UnlistedFile extra `elem`)

    describe "BK4 検証に通らない帳簿はバックアップしない" $ do
        it "refuses a folder that is not a book and a book that cannot be read" $
            \_ -> withTempDir \book -> withTempDir \dest -> do
                backupBook testKeys book testPeer dest now `shouldReturn` Left (NotABook book)
                saveHistory book =<< closingHistory
                files <- map snd <$> objectFiles book
                for_ (take 1 files) \f -> BS.writeFile f "broken"
                backupBook testKeys book testPeer dest now `returnsSatisfying` \case
                    Left (BackupStore _) -> True
                    _ -> False
                listDirectory dest `shouldReturn` []
    describe "記録のある帳簿のバックアップ・復元・検査" $ do
        it "omits local copies and scratch files and checks the original without rebuilding copies" $ \_ ->
            withApprovalBook \given -> withTempDir \dest -> do
                let
                    root = approvalRoot given
                    keys = approvalKeys given
                    record = root </> "record"
                    local = record </> "local"
                for_ ["local", "waiting", "refused"] \folder ->
                    BS.writeFile (record </> folder </> "private") "device"
                BS.writeFile (record </> "unrelated") "private"
                BS.writeFile (record </> "tmp" </> "unfinished") "partial"
                report <- expectRight "a backup" =<< backupBook keys root testPeer dest now
                names <- listDirectory (backupPath report </> "record")
                filter (`notElem` ["record.json", "commits", "packs", "witnesses", "attached"]) names `shouldBe` []
                for_ ["local", "tmp", "waiting", "refused"] \folder ->
                    doesDirectoryExist (backupPath report </> "record" </> folder) `shouldReturn` False
                removeDirectoryRecursive local
                createDirectory local
                _ <- expectRight "whole" =<< checkBook keys testPeer now root
                listDirectory local `shouldReturn` []
                _ <- openWith keys root
                commits <- listDirectory (record </> "commits")
                case commits of
                    [] -> expectationFailure "no commits"
                    f : _ -> do
                        BS.appendFile (record </> "commits" </> f) "x"
                        checkBook keys testPeer now root `returnsSatisfying` either (const True) (const False)
                        withTempDir (\folder -> backupBook keys root testPeer folder now)
                            `returnsSatisfying` either (const True) (const False)

        it "checks legacy local files but does not install them while awaiting keys" $ \_ ->
            withApprovalBook \given -> withTempDir \dest -> withTempDir \parent -> do
                report <-
                    expectRight "a backup" =<< backupBook (approvalKeys given) (approvalRoot given) testPeer dest now
                let
                    backup = backupPath report
                    manifest = backupManifestFile backup
                    path = "record" </> "local" </> "legacy"
                    bytes = "old copy"
                    target = parent </> "restored"
                raw <- BS.readFile manifest
                (_, catalog, _) <- expectRight "catalog" (parseBackup raw)
                let
                    old = catalog {catalogFiles = Map.insert path (sha256 bytes, BS.length bytes) (catalogFiles catalog)}
                createDirectory (backup </> "record" </> "local")
                BS.writeFile (backup </> path) bytes
                case Aeson.decodeStrict raw of
                    Just (Aeson.Object fields) ->
                        LBS.writeFile
                            manifest
                            (Aeson.encode (Aeson.Object (KeyMap.insert "catalog" (encodeCatalog testPeer old) fields)))
                    _ -> expectationFailure "no manifest"
                fresh <- memoryKeyStore
                _ <- expectRight "awaiting keys" =<< restoreBook fresh backup target otherPeer
                doesDirectoryExist (target </> "record" </> "local") `shouldReturn` False
                BS.appendFile (backup </> path) "x"
                verifyBackup backup `returnsSatisfying` either (const True) (const False)

        it "backs up the record, verifies without a key, restores verified, and checks" $ \_ ->
            withApprovalBook \given -> withTempDir \dest -> withTempDir \parent -> do
                report <-
                    expectRight "a backup"
                        =<< backupBook (approvalKeys given) (approvalRoot given) testPeer dest now
                backupTxCount report `shouldBe` length (openedTxHistory (approvalBook given))
                verifyBackup (backupPath report) `returnsSatisfying` either (const False) (> 0)
                doesDirectoryExist (backupPath report </> ".owl") `shouldReturn` False
                doesDirectoryExist (backupPath report </> "record") `shouldReturn` True
                manifest <- Aeson.decodeStrict <$> BS.readFile (backupManifestFile (backupPath report))
                case manifest of
                    Just (Aeson.Object o) -> KeyMap.keys o `shouldMatchList` ["catalog", "summary", "signature"]
                    _ -> expectationFailure "no manifest"
                checked <-
                    expectRight "a check" =<< checkBook (approvalKeys given) testPeer now (approvalRoot given)
                checkedTxs checked `shouldBe` backupTxCount report
                checkedState checked `shouldBe` openedState (approvalBook given)
                restored <-
                    restoreBook (approvalKeys given) (backupPath report) (parent </> "restored") testPeer
                case restored of
                    Right (RestoredVerified r) -> restoredTxCount r `shouldBe` backupTxCount report
                    other -> expectationFailure (show other)
                reopened <- openWith (approvalKeys given) (parent </> "restored")
                openedState reopened `shouldBe` openedState (approvalBook given)
        it "places the copy for a device without keys, and refuses altered or unsigned summaries" $ \_ ->
            withApprovalBook \given -> withTempDir \dest -> withTempDir \parent -> do
                report <-
                    expectRight "a backup"
                        =<< backupBook (approvalKeys given) (approvalRoot given) testPeer dest now
                fresh <- memoryKeyStore
                awaiting <- restoreBook fresh (backupPath report) (parent </> "copy") otherPeer
                case awaiting of
                    Right (RestoredAwaitingKeys path _ at) -> do
                        path `shouldBe` parent </> "copy"
                        at `shouldBe` now
                        doesDirectoryExist (path </> "record") `shouldReturn` True
                    other -> expectationFailure (show other)
                -- 署名を書き換えた目録は、鍵を持つ端末では確定しない
                raw <- BS.readFile (backupManifestFile (backupPath report))
                let
                    marker = "\"signature\":\""
                    (headPart, rest) = BS.breakSubstring marker raw
                case BS.uncons (BS.drop (BS.length marker) rest) of
                    Just (digit, tail') -> do
                        let
                            flipped = if digit == 48 then 49 else 48
                        BS.writeFile
                            (backupManifestFile (backupPath report))
                            (headPart <> marker <> BS.cons flipped tail')
                        restoreBook (approvalKeys given) (backupPath report) (parent </> "forged") testPeer
                            `returnsSatisfying` \case
                                Left (NotABackup _ BackupCatalogSignatureMismatch) -> True
                                _ -> False
                        doesDirectoryExist (parent </> "forged") `shouldReturn` False
                    Nothing -> expectationFailure "no signature"
                -- 記録のファイルを書き換えると、鍵なしの照合で分かる
                commits <- listDirectory (backupPath report </> "record" </> "commits")
                case commits of
                    f : _ -> do
                        BS.appendFile (backupPath report </> "record" </> "commits" </> f) "x"
                        verifyBackup (backupPath report) `returnsSatisfying` \case
                            Left (BackupDamaged _) -> True
                            _ -> False
                    [] -> expectationFailure "no commits"
