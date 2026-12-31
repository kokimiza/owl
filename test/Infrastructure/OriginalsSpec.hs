{-# LANGUAGE OverloadedRecordDot #-}

module Infrastructure.OriginalsSpec (spec) where

import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.Maybe (isJust, isNothing)
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Time.Clock (getCurrentTime)
import System.Directory (listDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Csv qualified as Csv
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Domain.Book (bookEvidence, bookPreservation, bookStorage)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.OpenBook
import Infrastructure.Storage.Local (requireOperation)
import Infrastructure.Store.BookKey (currentEvidenceKey, evidenceKeyAt)
import Infrastructure.Sync.Handler (sealEvidencePiece)
import Interface.Catalog.Language (Language (English, Japanese))
import Interface.Controller.Book.Status (runStatus)
import Interface.Presenter.Book.Check (presentCheck)
import Interface.Presenter.Evidence.Search (presentOriginal)
import Query.EvidenceSearch (searchEvidence)
import Query.OriginalPlacesView (OriginalPlacesView (..), originalPlaces)
import Support.AppFixtures (createRequest)
import Support.Commands (said)
import Support.Platform (hushwayExecutable)
import Support.Store (storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Storage qualified as S


expectRight :: Show e => IO (Either e a) -> IO a
expectRight action = action >>= either (fail . show) pure


data Fixture = Fixture {
    root :: FilePath
    , disk :: FilePath
    , book :: OpenBook
    , evidence :: E.EvidenceId
    , recovery :: RecoveryCode
    }


day :: Day
day = fromGregorian 2026 2 28


amount :: Integer
amount = 10 ^ (24 :: Int)


fields :: E.DocumentFields
fields =
    E.noDocumentFields {
        E.dfTransactionDate = Just day
        , E.dfAmount = Just (Money JPY amount)
        , E.dfCounterpartyName = Just "Example, Inc."
        }


query :: Search
query = Search (Just day) (Just day) (Just amount) (Just amount) (Just "EXAMPLE")


reopen :: FilePath -> IO OpenBook
reopen dir = expectRight (openBook testKeys testPeer (declaredUser "owner") dir)


withOriginal :: ActionWith Fixture -> IO ()
withOriginal run = withTempDir \dir -> do
    blank <- reopen dir
    code <- newRecoveryCode
    initial <- expectRight (prepareBook blank code)
    (created, _) <- expectRight (runUseCase initial \env st -> createBook env st createRequest)
    let
        file = dir </> "input.pdf"
        storage = dir </> "disk"
    BS.writeFile file "PDF bytes"
    (saved, key) <- expectRight (importOriginal created storage file E.Invoice fields)
    run (Fixture dir storage saved key code)


original :: FilePath -> IO FilePath
original dir = do
    names <- listDirectory dir
    case names of
        [name] -> pure (dir </> name)
        _ -> fail ("Expected one original, found " <> show names)


locations :: Fixture -> OpenBook -> [S.StorageLocation]
locations f session = S.findActiveLocationsOf f.evidence (bookStorage session.openedState)


measures :: Fixture -> IO [P.MeasureKind]
measures f = do
    saved <- reopen f.root
    pure (map P.recordMeasure (P.findRecordsOf f.evidence (bookPreservation saved.openedState)))


spec :: Spec
spec = around withOriginal $ describe "electronic originals" do
    it "AC-124 FR-STG-008 shows one recorded location until a manual copy is scanned" \f -> do
        exe <- hushwayExecutable
        now <- getCurrentTime
        let
            folder = f.root </> "external"
            displays lang = do
                status <- runStatus lang testKeys testPeer f.root Nothing
                checked <- checkBook testKeys testPeer now f.root
                pure [said status, said (presentCheck lang checked)]
        for_ [(Japanese, "1か所だけの原本は 1 件"), (English, "only one recorded location in this book: 1")] \(lang, label) -> do
            linesShown <- displays lang
            for_ linesShown \shown -> do
                shown `shouldSatisfy` T.isInfixOf label
                shown `shouldSatisfy` T.isInfixOf "owl storage scan --storage ID --disk DIR"
        (registered, provider) <- expectRight (registerDisk f.book S.LocalFilesystem folder)
        length (locations f registered) `shouldBe` 1
        BS.writeFile (folder </> "copy.pdf") "PDF bytes"
        report <- expectRight (scanOriginals exe testKeys testPeer registered provider folder False)
        scanRecorded report `shouldBe` 1
        saved <- reopen f.root
        length (locations f saved) `shouldBe` 2
        for_ [Japanese, English] \lang -> do
            linesShown <- displays lang
            for_ linesShown \shown -> shown `shouldNotSatisfy` T.isInfixOf "owl storage scan"
    it "CR4 原本の保存と転送には帳簿の記録に対応する鍵が要る" \f -> do
        let
            Id evidenceId = f.evidence
            otherKeys = testKeys {fetchSecret = const (pure (Right (Just (BA.convert (BS.replicate 32 7)))))}
            incomplete = f.book {openedChronicle = Nothing, openedKeys = otherKeys}
            seal b = sealEvidencePiece testKeys b evidenceId 0 3 "PDF"
        seal f.book >>= (`shouldSatisfy` isJust)
        fmap isNothing (currentEvidenceKey incomplete) `shouldReturn` True
        fmap isNothing (evidenceKeyAt incomplete 1) `shouldReturn` True
        fmap isNothing (sealEvidencePiece otherKeys incomplete evidenceId 0 3 "PDF") `shouldReturn` True
    describe "local provider" do
        it "FR-STG-001 registers a second disk and refuses the same identity twice" \f -> do
            let
                external = f.root </> "external"
            (saved, _) <- expectRight (registerDisk f.book S.ExternalDisk external)
            providers <- reopen f.root
            length (S.findAllStorage (bookStorage providers.openedState)) `shouldBe` 2
            duplicate <- registerDisk saved S.LocalFilesystem external
            isLeft duplicate `shouldBe` True
            storedTxCount f.root `shouldReturn` 3
        for_ [S.DeleteObject, S.MoveObject, S.CheckRetention] \op ->
            it ("ST2 rejects " <> show op) \_ -> do
                requireOperation op `shouldBe` Left (UnsupportedOperation op)
    describe "AC-055 AC-089 FR-SYN-008 原本は同期で渡さない" do
        it "AC-055 AC-089 offers peers only sealed objects: the original is neither listed nor contained" \f -> do
            commits <- listDirectory (f.root </> "record" </> "commits")
            commits `shouldSatisfy` (not . null)
            for_ commits \name -> do
                bytes <- BS.readFile (f.root </> "record" </> "commits" </> name)
                BS.isInfixOf "PDF bytes" bytes `shouldBe` False
                BS.isInfixOf "Example, Inc." bytes `shouldBe` False
    describe "NFR-BKP-002 原本のある保存先" do
        let
            places b = (originalCount p, map snd (originalsAt p), originalsWithoutPlace p)
                where
                    p = originalPlaces b.openedState
        it "NFR-BKP-002 counts one original once, and names every storage that holds it" \f -> do
            places f.book `shouldBe` (1, [1], 0)
            saved <-
                expectRight (recordFetchedOriginalFile f.book (f.root </> "second") f.evidence "me" "PDF bytes")
            places saved `shouldBe` (1, [1, 1], 0)
    describe "recordFetchedOriginalFile" do
        it "FR-EVD-011 registers the new folder with the fetched original" \f -> do
            let
                fetched = f.root </> "fetched"
            recorded <- storedTxCount f.root
            saved <- expectRight (recordFetchedOriginalFile f.book fetched f.evidence "me" "PDF bytes")
            readLocalOriginal saved fetched f.evidence `shouldReturn` Just "PDF bytes"
            storedTxCount f.root `shouldReturn` recorded + 1
            again <- reopen f.root
            length (S.findAllStorage (bookStorage again.openedState)) `shouldBe` 2
            length (S.findActiveLocationsOf f.evidence (bookStorage again.openedState)) `shouldBe` 2
    describe "importOriginal" do
        it "FR-EVD-001 画像で届いた電子取引データも、種類の分かる原本として記録する" \f -> do
            let
                file = f.root </> "screen.PNG"
            BS.writeFile file "PNG bytes"
            (saved, key) <- expectRight (importOriginal f.book f.disk file E.Receipt fields)
            evidence <-
                maybe (fail "expected evidence") pure (E.findEvidence key (bookEvidence (openedState saved)))
            E.artifactMediaType (E.originalArtifact evidence) `shouldBe` "image/png"
            E.acquisitionMethod (E.artifactAcquisition (E.originalArtifact evidence))
                `shouldBe` E.ElectronicTransaction
        it "FR-STG-003 persists a dated verification in the acquisition Tx" \f -> do
            storedTxCount f.root `shouldReturn` 2
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            path <- original f.disk
            BS.readFile (f.root </> "input.pdf") `shouldReturn` "PDF bytes"
            BS.readFile path `shouldReturn` "PDF bytes"
            case locations f saved of
                [location] | [v] <- S.locationVerifications location -> do
                    S.verificationResult v `shouldBe` S.Passed
                    S.lastVerifiedAt location `shouldBe` Just (S.verifiedAt v)
                    S.currentObservation location
                        `shouldBe` Just (S.Observation S.Verified (S.verifiedAt v) (S.FromVerification (S.verificationId v)))
                _ -> expectationFailure "Expected one verified location"
        it "NFR-REL-001 leaves no partial registration or copy on duplicate import" \f -> do
            previousFiles <- listDirectory f.disk
            result <- importOriginal f.book f.disk (f.root </> "input.pdf") E.Invoice fields
            isLeft result `shouldBe` True
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            storedTxCount f.root `shouldReturn` 2
            listDirectory f.disk `shouldReturn` previousFiles
        it "NFR-REL-001 commits nothing when writing to the provider fails" \f -> do
            let
                source = f.root </> "second"
            BS.writeFile source "other"
            result <- importOriginal f.book (f.root </> "input.pdf") source E.Invoice fields
            isLeft result `shouldBe` True
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            storedTxCount f.root `shouldReturn` 2
        it "CHK-STG-03 keeps an original whose record was not saved out of the book, and reuses it" \f -> do
            let
                source = f.root </> "second.pdf"
                -- 承認できる人がいないのに承認を求めるので、原本を書いた後、記録の前に断られる
                unapprovable = f.book {openedPresence = Just (Presence Nothing True (\_ -> fail "not asked"))}
            BS.writeFile source "new bytes"
            result <- importOriginal unapprovable f.disk source E.Invoice fields
            case result of
                Left (CommitFailed (Unapproved NoApprover)) -> pure ()
                other -> expectationFailure ("Expected a refused commit, got " <> show (snd <$> other))
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            unused <- expectRight (checkOriginals saved f.disk)
            length unused `shouldBe` 1
            (recovered, key) <- expectRight (importOriginal saved f.disk source E.Invoice fields)
            map fst unused `shouldBe` [key]
            checkOriginals recovered f.disk `shouldReturn` Right []
        it "9.5.1 imports after records another session added since the book was opened" \f -> do
            let
                source = f.root </> "second.pdf"
            BS.writeFile source "new bytes"
            (current, _) <- expectRight (verifyOriginals f.book f.disk)
            openedState current `shouldNotBe` f.book.openedState
            (imported, key) <- expectRight (importOriginal f.book f.disk source E.Invoice fields)
            saved <- reopen f.root
            saved.openedState `shouldBe` imported.openedState
            isJust (E.findEvidence key (bookEvidence saved.openedState)) `shouldBe` True
            checkOriginals saved f.disk `shouldReturn` Right []
    describe "searchEvidence" do
        it "AC-078 shows the Japanese name and marks a missing assessment for review" \f -> do
            let
                file = f.root </> "japanese.pdf"
                name = "株式会社サンプル"
            BS.writeFile file "Japanese invoice"
            (saved, key) <-
                expectRight (importOriginal f.book f.disk file E.Invoice fields {E.dfCounterpartyName = Just name})
            now <- getCurrentTime
            let
                output = T.unlines (presentOriginal Japanese now saved.openedState key)
            output `shouldSatisfy` T.isInfixOf name
            output `shouldSatisfy` T.isInfixOf "要確認"
            output `shouldSatisfy` (not . T.isInfixOf "LocalFilesystem")
            output `shouldSatisfy` (not . T.isInfixOf "ListObjects")
            output `shouldSatisfy` (not . T.isInfixOf "Unconfirmed")
        it "FR-ETX-003 NFR-PRF-008 answers from the opened book, before and after reopening" \f -> do
            let
                path = f.root </> "next.pdf"
            BS.writeFile path "second original"
            (next, key) <- expectRight (importOriginal f.book f.disk path E.Invoice fields)
            searchEvidence query f.book.openedState `shouldBe` [f.evidence]
            searchEvidence query next.openedState `shouldMatchList` [f.evidence, key]
            saved <- reopen f.root
            searchEvidence query saved.openedState `shouldMatchList` [f.evidence, key]
    describe "verifyOriginals" do
        it "ST4 authenticates the registered locator after key rotation" \f -> do
            rotated <- expectRight (rotateWithDistribution f.book f.recovery)
            snd rotated `shouldBe` 2
            saved <- reopen f.root
            (_, results) <- expectRight (verifyOriginals saved f.disk)
            results `shouldBe` [S.Passed]
        it "ST4 records corruption, absence and recovery separately" \f -> do
            path <- original f.disk
            BS.writeFile path "tampered"
            (corrupt, failed) <- expectRight (verifyOriginals f.book f.disk)
            failed `shouldBe` [S.Failed S.HashMismatch]
            removeFile path
            (absent, missing) <- expectRight (verifyOriginals corrupt f.disk)
            missing `shouldBe` [S.Failed S.ObjectNotFound]
            BS.writeFile path "PDF bytes"
            (recovered, passed) <- expectRight (verifyOriginals absent f.disk)
            passed `shouldBe` [S.Passed]
            let
                history = concatMap S.locationVerifications (locations f recovered)
                resultsFor kind = [S.verificationResult check | check <- history, S.verificationKind check == kind]
            resultsFor S.ContentHashVerified
                `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Failed S.HashMismatch, S.Passed]
            resultsFor S.StorageObjectExists `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Passed]
            resultsFor S.StorageObjectReadable `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Passed]
        it "ST4 distinguishes an unreachable disk from a missing object" \f -> do
            (_, results) <- expectRight (verifyOriginals f.book (f.root </> "offline"))
            results `shouldBe` [S.Failed S.StorageUnreachable]
    describe "exportOriginals" do
        it "FR-INS-004 refuses to overwrite an existing destination" \f -> do
            result <- exportOriginals f.book f.disk day day f.root
            isLeft result `shouldBe` True
            storedTxCount f.root `shouldReturn` 2
        it "FR-INS-004 never copies a corrupted original" \f -> do
            path <- original f.disk
            BS.writeFile path "corrupt"
            let
                out = f.root </> "output"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Failed S.HashMismatch]
            listDirectory (out </> "originals") `shouldReturn` []
        it "FR-INS-001 excludes originals outside the requested period" \f -> do
            let
                out = f.root </> "empty"
            (_, results) <- expectRight (exportOriginals f.book f.disk (addDays 1 day) (addDays 2 day) out)
            results `shouldBe` []
            listDirectory (out </> "originals") `shouldReturn` []
            storedTxCount f.root `shouldReturn` 2
        it "AC-079 verifies originals, round-trips CSV and persists the measure" \f -> do
            let
                out = f.root </> "out"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Passed]
            path <- original (out </> "originals")
            BS.readFile path `shouldReturn` "PDF bytes"
            csv <- LBS.readFile (out </> "index.csv")
            case fmap toList (Csv.decode Csv.HasHeader csv) of
                Right [row] -> (row :: [BS.ByteString]) `shouldContain` ["Example, Inc."]
                _ -> expectationFailure "Expected one CSV data row"
            recorded <- measures f
            recorded `shouldContain` [P.ExportedForInspection]
            -- FR-INS-005: 同じフォルダに完全版の区画（会計記録・判定・訂正・監査の証跡）
            complete <- BS.readFile (out </> "complete.json")
            complete `shouldSatisfy` BS.isInfixOf "\"kind\": \"inspection\""
            complete `shouldSatisfy` BS.isInfixOf "\"audit_trail\""
            complete `shouldSatisfy` BS.isInfixOf "\"needs_review\""
            complete `shouldSatisfy` BS.isInfixOf "\"encrypted\": false"
            -- 表紙（README）・人間向け原本名・日本語index・帳簿の表を同梱する
            readme <- BS.readFile (out </> "README.txt")
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf "税務調査向け出力"
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf "対象期間"
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf "ファイル一覧"
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf "検索方法"
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf "index.csv"
            -- 対応表の証憑 ID は index.csv と同じ表記（表紙から一覧を検索できる）
            let
                Id evidenceUuid = f.evidence
            TE.decodeUtf8 readme `shouldSatisfy` T.isInfixOf ("（証憑ID " <> UUID.toText evidenceUuid <> "）")
            names <- listDirectory (out </> "originals")
            names `shouldSatisfy` all (T.isSuffixOf ".pdf" . T.pack)
            csvBytes <- BS.readFile (out </> "index.csv")
            BS.take 3 csvBytes `shouldBe` BS.pack [0xEF, 0xBB, 0xBF]
            TE.decodeUtf8 csvBytes `shouldSatisfy` T.isInfixOf "分類"
            TE.decodeUtf8 csvBytes `shouldSatisfy` T.isInfixOf "検証結果"
            TE.decodeUtf8 csvBytes `shouldSatisfy` T.isInfixOf "文書種別"
            TE.decodeUtf8 csvBytes `shouldSatisfy` T.isInfixOf "関連仕訳ID"
            TE.decodeUtf8 csvBytes `shouldSatisfy` T.isInfixOf "勘定科目"
            for_
                ["01_仕訳帳.csv", "02_総勘定元帳.csv", "03_試算表.csv", "04_貸借対照表.csv", "05_損益計算書.csv"]
                \name ->
                    BS.readFile (out </> name) >>= \bytes ->
                        BS.take 3 bytes `shouldBe` BS.pack [0xEF, 0xBB, 0xBF]
        it "FR-INS-004 lists missing originals without recording success" \f -> do
            path <- original f.disk
            removeFile path
            let
                out = f.root </> "out"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Failed S.ObjectNotFound]
            csv <- BS.readFile (out </> "index.csv")
            TE.decodeUtf8 csv `shouldSatisfy` T.isInfixOf "原本が見つからない"
            recorded <- measures f
            recorded `shouldNotContain` [P.ExportedForInspection]
