-- | 記録の写し（設計書 9.13.5）：写しからの読込は検証し直した読込と等しく、合わない写しは使わず、残さない。
module Infrastructure.Store.RecordCopySpec (spec) where

import Control.Monad (void)
import Data.ByteArray (ScrubbedBytes)
import Data.Foldable (for_)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (listToMaybe)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (takeBaseName, takeDirectory, (</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), readKey)
import Infrastructure.Store.AttestationCache (attestationCacheKey, loadAttestations)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Pack
import Infrastructure.Store.RecordCopy
import Infrastructure.Store.Tx
import Support.Fixtures (expectJust, expectRight)
import Support.Heap (deferredWithin)
import Support.History (History (..), richHistory)
import Support.Store (saveHistory, testKeys, testPeer)
import Support.TempDir (withTempDir)


{- | すべてのオブジェクトを Pack にまとめ、写しを作った帳簿。
まとめた後に一度開いてあり、写しはその読込が書いたものである。
-}
packedBook :: FilePath -> IO History
packedBook root = do
    h <- richHistory
    saveHistory root h
    void (packLoose 7 root)
    packs <- packFiles root
    length packs `shouldSatisfy` (> 3)
    void (opened root)
    copies root `shouldReturn` Set.fromList (map takeBaseName packs)
    pure h


opened, verified :: FilePath -> IO StoredBook
opened root = expectRight "the book" =<< loadBook testKeys root testPeer
verified root = expectRight "the verified book" =<< loadBookFull testKeys root testPeer


copies :: FilePath -> IO (Set.Set FilePath)
copies root = Set.fromList . map takeBaseName <$> listDirectory (copiesDir root)


copiesDir :: FilePath -> FilePath
copiesDir root = takeDirectory (recordCopyPath root "any.owlpack")


somePack :: FilePath -> IO FilePath
somePack root = packFiles root >>= expectJust "a pack" . listToMaybe


deviceSeed :: StoredBook -> IO (ScrubbedBytes, BookId)
deviceSeed stored = do
    book@(Id repo) <- expectJust "the book ID" (storedBookId stored)
    seed <- expectRight "the signing key" =<< readKey testKeys repo testPeer SigningKey
    (,book) <$> expectJust "the signing key" seed


deviceKey :: StoredBook -> IO ScrubbedBytes
deviceKey = fmap (uncurry recordCopyKey) . deviceSeed


sourceOf :: FilePath -> IO PackSource
sourceOf pack = packSource pack <$> readStrict pack


{- | この端末の鍵で、一つの Tx の記録した時刻とダイジェストだけを変えた写しを置く。写しを読んだかどうかを、読んだ帳簿から見分ける
（実際には、OWL の不具合でしか起きない）。変えた Tx の ID を返す。
-}
plantWrongCopy :: FilePath -> FilePath -> IO (Id 'KTx)
plantWrongCopy root pack = do
    key <- opened root >>= deviceKey
    source <- sourceOf pack
    rows <- expectJust "the copy" =<< loadRecordCopy key root source
    case break (\(_, row) -> row /= Nothing) rows of
        (earlier, (objectId, Just stored) : later) -> do
            let
                body = stxBody stored
                header = bodyHeader body
                wrong =
                    stored {
                        stxDigest = sha256 "wrong"
                        , stxBody = body {bodyHeader = header {txRecordedAt = read "2001-01-01 00:00:00 UTC"}}
                        }
            saveRecordCopy key root source (earlier <> ((objectId, Just wrong) : later))
            pure (txId header)
        _ -> fail "the copy has no transaction"


recordedAt :: Id 'KTx -> StoredBook -> IO String
recordedAt tx stored =
    show . txRecordedAt . bodyHeader . stxBody
        <$> expectJust "the transaction" (Map.lookup tx (storedTxs stored))


spec :: Spec
spec = describe "Infrastructure.Store.RecordCopy" $ parallel $ around withTempDir do
    describe "P-14 9.13.5 写しから開いた帳簿は、すべてを検証し直した帳簿と等しい" $ do
        it "P-14 opens the same book with copies of all, some, or none of the packs" \root -> do
            h <- packedBook root
            full <- verified root
            storedState full `shouldBe` historyState h
            packs <- packFiles root
            for_ [[], take 1 packs, drop 1 packs, packs] \removed -> do
                for_ removed (removeFile . recordCopyPath root)
                stored <- opened root
                storedTxs stored `shouldBe` storedTxs full
                storedState stored `shouldBe` historyState h
                reportProblems (storedReport stored) `shouldBe` []
                -- 欠けていた写しは作り直されている
                copies root `shouldReturn` Set.fromList (map takeBaseName packs)
        it "reads the transactions from the copy, and keeps no attestation for the packed objects" \root -> do
            _ <- packedBook root
            pack <- somePack root
            tx <- plantWrongCopy root pack
            stored <- opened root
            recordedAt tx stored `shouldReturn` "2001-01-01 00:00:00 UTC"
            (seed, book) <- deviceSeed stored
            packed <- Set.fromList <$> packedIds root
            kept <- loadAttestations (attestationCacheKey seed book) root
            Set.intersection packed (Map.keysSet kept) `shouldBe` Set.empty
        it "takes a loose object over the one in the pack, as without a copy" \root -> do
            h <- packedBook root
            pack <- somePack root
            objects <- expectRight "the pack" . decodePack =<< readStrict pack
            tx <- plantWrongCopy root pack
            wrong <- opened root
            storedState wrong `shouldNotBe` historyState h
            target <- stxObject <$> expectJust "the transaction" (Map.lookup tx (storedTxs wrong))
            let
                file = objectPath root target
            createDirectoryIfMissing True (takeDirectory file)
            BS.writeFile file =<< expectJust "the object" (lookup target objects)
            storedState <$> opened root `shouldReturn` historyState h
            -- 壊れたばらのファイルなら、写しがあっても読まない
            BS.writeFile file "broken"
            loadBook testKeys root testPeer >>= (`shouldSatisfy` either (const True) (const False))
        it "12.4 keeps no deferred value in the transactions read from copies" \root -> do
            _ <- packedBook root
            stored <- opened root
            found <- concat <$> traverse (deferredWithin 50) (Map.elems (storedTxs stored))
            Set.toList (Set.fromList found) `shouldBe` []

    describe "9.13.5 NFR-SEC-016 合わない写しは使わない" $ do
        it "FR-VER-006 verifies a pack whose bytes changed, even when a copy covers its former bytes" \root -> do
            _ <- packedBook root
            pack <- somePack root
            bytes <- readStrict pack
            -- 大きさを保ったまま、最後のオブジェクトの末尾を壊す
            BS.writeFile pack (BS.dropEnd 1 bytes <> BS.singleton (BS.last bytes + 1))
            loadBook testKeys root testPeer >>= (`shouldSatisfy` either (const True) (const False))
        it "refuses a copy of another pack, of another key, cut short, or damaged" \root -> do
            _ <- packedBook root
            key <- opened root >>= deviceKey
            packs <- packFiles root
            (one, two) <- case packs of
                a : b : _ -> pure (a, b)
                _ -> fail "needs two packs"
            source <- sourceOf one
            loadRecordCopy key root source >>= (`shouldSatisfy` (/= Nothing))
            let
                file = recordCopyPath root one
            good <- readStrict file
            loadRecordCopy (BA.convert (BS.replicate 32 9)) root source `shouldReturn` Nothing
            for_ [BS.take 100 good, BS.empty, BS.map (+ 1) good, good <> "x"] \bad -> do
                BS.writeFile file bad
                loadRecordCopy key root source `shouldReturn` Nothing
            copyFile (recordCopyPath root two) file
            loadRecordCopy key root source `shouldReturn` Nothing
        it "separates the key of the copies from the key of the attestations and between books" \root -> do
            _ <- packedBook root
            (seed, book) <- opened root >>= deviceSeed
            recordCopyKey seed book `shouldNotBe` attestationCacheKey seed book
            recordCopyKey seed book `shouldNotBe` recordCopyKey seed (Id UUID.nil)
        it "opens the book and replaces the copy when it cannot be read" \root -> do
            h <- packedBook root
            pack <- somePack root
            BS.writeFile (recordCopyPath root pack) "broken"
            stored <- opened root
            storedState stored `shouldBe` historyState h
            key <- deviceKey stored
            source <- sourceOf pack
            loadRecordCopy key root source >>= (`shouldSatisfy` (/= Nothing))
        it "opens the book when the copies cannot be written" \root -> do
            h <- packedBook root
            packs <- packFiles root
            for_ packs (removeFile . recordCopyPath root)
            -- 写しの場所に、中身のあるフォルダを置く（名前の変更が失敗する）
            for_ packs \pack -> do
                createDirectoryIfMissing True (recordCopyPath root pack)
                BS.writeFile (recordCopyPath root pack </> "inside") "x"
            stored <- opened root
            storedState stored `shouldBe` historyState h

    describe "9.13.5 owl check は写しを使わない" $ do
        it "verifies everything, reports a copy that differs, and rebuilds it" \root -> do
            h <- packedBook root
            pack <- somePack root
            reportCopiesDiffer . storedReport <$> verified root `shouldReturn` False
            tx <- plantWrongCopy root pack
            checked <- verified root
            storedState checked `shouldBe` historyState h
            reportCopiesDiffer (storedReport checked) `shouldBe` True
            recordedAt tx checked >>= (`shouldNotBe` "2001-01-01 00:00:00 UTC")
            -- 作り直したので、次に開いたときも、次の検査でも正しい
            storedTxs <$> opened root `shouldReturn` storedTxs checked
            reportCopiesDiffer . storedReport <$> verified root `shouldReturn` False
        it "finds a pack with a forged object although a copy vouches for the former bytes" \root -> do
            _ <- packedBook root
            pack <- somePack root
            objects <- expectRight "the pack" . decodePack =<< readStrict pack
            swapped <- case objects of
                (a, x) : (b, y) : rest -> expectJust "objects" (nonEmpty ((a, y) : (b, x) : rest))
                _ -> fail "needs two objects"
            LBS.writeFile pack (encodePack swapped)
            loadBook testKeys root testPeer >>= (`shouldSatisfy` either (const True) (const False))
            loadBookFull testKeys root testPeer >>= (`shouldSatisfy` either (const True) (const False))

    describe "9.13.5 9.15.3 今の Pack に対応しない写しを残さない" $ do
        it "deletes the copies of packs that are gone and the leftovers of an interrupted write" \root -> do
            _ <- packedBook root
            packs <- packFiles root
            pack <- somePack root
            let
                gone = copiesDir root </> UUID.toString UUID.nil <> ".owlcopy"
                interrupted = copiesDir root </> "sealed.tmp123"
            copyFile (recordCopyPath root pack) gone
            copyFile (recordCopyPath root pack) interrupted
            void (opened root)
            doesFileExist gone `shouldReturn` False
            doesFileExist interrupted `shouldReturn` False
            copies root `shouldReturn` Set.fromList (map takeBaseName packs)
