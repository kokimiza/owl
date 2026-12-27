-- | 保存オブジェクトを Pack にまとめる（設計書 9.5.4）：形式の往復と拒否、まとめても帳簿が変わらないこと、中断と破損。
module Infrastructure.Store.PackSpec (spec) where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, readMVar)
import Control.Exception (finally, throwIO)
import Control.Monad (replicateM, replicateM_)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (catMaybes, mapMaybe)
import Data.UUID.Types (UUID)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book (TxHeader (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Epoch (Epoch (..))
import Infrastructure.Codec (encodeTxBody)
import Infrastructure.Codec.Redactable (newSaltSeed)
import Infrastructure.Store.Layout (readStrict, withLock)
import Infrastructure.Store.Object (maxObjectBytes, objectFiles, objectPath)
import Infrastructure.Store.Pack
import Infrastructure.Store.Tx
import Infrastructure.Sync.Store (oversizedObjects, syncInventory, syncObjectBytes)
import Support.AppFixtures (createRequest, purchaseContent)
import Support.Fixtures (expectRight)
import Support.History (History (..), closingHistory, commit, recording)
import Support.Store (saveHistory, sealTx, testKeys, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = describe "Infrastructure.Store.Pack" $ do
    it
        "FR-SYN-009 9.11.5 names the objects too large to send, packed or not, and answers that it has none to send"
        $ withTempDir \root -> do
            let
                object n = UUID.fromWords64 0x0197000000007000 (0x8000000000000000 + n)
                over = BS.replicate (maxObjectBytes + 1) 1
            for_ [(1, over), (2, BS.replicate maxObjectBytes 1), (3, over)] \(n, bytes) ->
                writeLoose (objectPath root (object n)) bytes
            _ <- packLarge largeObject root [object 1]
            sort <$> oversizedObjects root `shouldReturn` [object 1, object 3]
            for_ [1, 3] \n -> (fmap BS.length <$> syncObjectBytes root (object n)) `shouldReturn` Nothing
            (fmap BS.length <$> syncObjectBytes root (object 2)) `shouldReturn` Just maxObjectBytes
    describe "9.5.4 形式" $ do
        it "returns every object, byte for byte, in the order of the IDs" $ property $ forAll someObjects \objects ->
            fmap decoded (nonEmpty objects) === fmap (const (Right (sortOn fst objects))) (nonEmpty objects)
        it "refuses a pack that is cut short or continued" $ property $ forAll someObjects \objects ->
            forAll (choose (1, 30)) \n -> case nonEmpty objects of
                Nothing -> property Discard
                Just some ->
                    let
                        bytes = LBS.toStrict (encodePack some)
                    in
                        decodePack (BS.dropEnd n bytes) `shouldSatisfyP` isLeft
                            .&&. decodePack (bytes <> BS.replicate n 0) `shouldSatisfyP` isLeft
        it "refuses another format, an empty pack, and an index out of order or with an ID twice" $ do
            let
                pack ids = LBS.toStrict (encodePack ids)
                one = pack ((UUID.nil, "a") :| [])
                -- 索引の最初の ID を最大の値にする
                high = BS.take 13 two <> BS.replicate 16 255 <> BS.drop 29 two
                two = pack ((UUID.nil, "a") :| [(UUID.fromWords64 0 1, "b")])
                same = BS.take 48 two <> BS.singleton 0 <> BS.drop 49 two
            decodePack one `shouldBe` Right [(UUID.nil, "a")]
            for_ ["", "OWLPACK1\n", "OWLPACK1\n\0\0\0\0", "OWLPACK2\n" <> BS.drop 9 one, high, same] \bad ->
                decodePack bad `shouldSatisfy` isLeft

    describe "9.5.4 まとめる" $ around withTempDir $ do
        it "keeps the book, the IDs and the bytes of every object, and leaves fewer than a pack loose" \root -> do
            h <- savedHistory root
            before' <- everyObject root
            length before' `shouldSatisfy` (> 3)
            packLoose 3 root `shouldReturn` True
            loose <- objectFiles root
            length loose `shouldSatisfy` (< 3)
            packs <- packFiles root
            length packs `shouldBe` length before' `div` 3
            everyObject root `shouldReturn` before'
            sameBook h root
        it "changes nothing while too few objects are loose" \root -> do
            _ <- savedHistory root
            files <- objectFiles root
            packLoose (length files + 1) root `shouldReturn` False
            objectFiles root `shouldReturn` files
            packFiles root `shouldReturn` []
        it "packs by itself when enough objects are loose, and the next record still joins the tip" \root -> do
            h <- closingHistory
            case (historyTxs h, reverse (historyTxs h)) of
                (_ : (header, events) : _, (lastHeader, lastEvents) : earlier) -> do
                    saveHistory root h {historyTxs = reverse earlier}
                    before' <- expectRight "the book" =<< loadBook testKeys root testPeer
                    -- 同じ Tx を別の ID のオブジェクトにも保存した写し（中身が同じ重複は一つにまとまる）で、ばらの数を満たす
                    body <-
                        expectRight "the body" $
                            encodeTxBody
                                (\t -> stxDigest <$> Map.lookup t (storedTxs before'))
                                testPeer
                                (Epoch 1)
                                header
                                (toList events)
                    for_ [1 .. fromIntegral packCapacity] \n -> do
                        let
                            copy = UUID.fromWords64 0 n
                        (_, bytes) <- sealTx testKeys testPeer copy (txBook header) body
                        writeLoose (objectPath root copy) (LBS.toStrict bytes)
                    known <- expectRight "the book" =<< loadBook testKeys root testPeer
                    packFiles root `shouldReturn` []
                    seed <- newSaltSeed
                    (appended, _, _) <-
                        expectRight "saved"
                            =<< appendKnown testKeys seed root testPeer known (storedTips known) lastHeader (toList lastEvents) []
                    (length <$> packFiles root) `shouldReturn` 1
                    (length <$> objectFiles root) >>= (`shouldSatisfy` (< packCapacity))
                    -- 追記が返す正本は、まとめた後の置き場所と結び付いている（次の追記が読み直さずに済む）
                    reloaded <- expectRight "the book" =<< loadBook testKeys root testPeer
                    storedSnapshot appended `shouldBe` storedSnapshot reloaded
                    sameBook h root
                _ -> expectationFailure "history too short"
        it
            "9.5.3 reads one copy when it stopped before the loose files were removed, and tidies up the next time"
            \root -> do
                h <- savedHistory root
                files <- looseContents root
                packLoose (length files) root `shouldReturn` True
                for_ files \(_, file, bytes) -> writeLoose file bytes
                sameBook h root
                packLoose (length files) root `shouldReturn` True
                objectFiles root `shouldReturn` []
                (length <$> packFiles root) `shouldReturn` 1
                sameBook h root
        it "reads the book while another process packs it" \root -> do
            h <- savedHistory root
            finished <- newEmptyMVar
            -- 書く処理と同じく、ロックの中でまとめる。読む側は、読み直してもそろわなければロックを待って読む
            _ <- forkFinally (withLock root testPeer (Right <$> packLoose 1 root)) (putMVar finished)
            -- 読むほうが先に失敗しても、まとめ終わるのを待ってからフォルダを消す
            replicateM_ 5 (sameBook h root) `finally` readMVar finished
            packed <- either throwIO pure =<< readMVar finished
            expectRight "packed" packed `shouldReturn` True
            sameBook h root

    describe "9.5.4 NFR-PRF-006 大きいオブジェクトは、たまるのを待たずに 1 件で Pack にする" $ around withTempDir $ do
        it "packs each named object that is large enough, by itself, and leaves the others loose" \root -> do
            h <- savedHistory root
            before' <- everyObject root
            files <- looseContents root
            let
                bySize = sortOn (\(_, _, bytes) -> BS.length bytes) files
                limit = maximum (0 : [BS.length bytes | (_, _, bytes) <- drop (length files - 2) bySize])
                large = [(i, bytes) | (i, _, bytes) <- files, BS.length bytes >= limit]
                small = [i | (i, _, bytes) <- files, BS.length bytes < limit]
            length large `shouldSatisfy` (> 0)
            length small `shouldSatisfy` (> 0)
            packLarge (fromIntegral limit) root small `shouldReturn` False
            packFiles root `shouldReturn` []
            packLarge (fromIntegral limit) root (UUID.nil : small <> map fst large) `shouldReturn` True
            packed <- traverse (fmap decodePack . readStrict) =<< packFiles root
            sortOn show packed `shouldBe` sortOn show [Right [object] | object <- large]
            (sort . map (\(i, _, _) -> i) <$> looseContents root) `shouldReturn` sort small
            everyObject root `shouldReturn` before'
            sameBook h root
        it "packs a large record as soon as it is recorded, and the next record still joins the tip" \root -> do
            h <- largeLast
            case reverse (historyTxs h) of
                (lastHeader, lastEvents) : earlier -> do
                    saveHistory root h {historyTxs = reverse earlier}
                    packFiles root `shouldReturn` []
                    known <- expectRight "the book" =<< loadBook testKeys root testPeer
                    seed <- newSaltSeed
                    (appended, _, _) <-
                        expectRight "saved"
                            =<< appendKnown testKeys seed root testPeer known (storedTips known) lastHeader (toList lastEvents) []
                    pack <- onlyPack root
                    objects <- expectRight "the pack" . decodePack =<< readStrict pack
                    map fst objects
                        `shouldBe` [stxObject tx | Just tx <- [Map.lookup (txId lastHeader) (storedTxs appended)]]
                    (length <$> objectFiles root) `shouldReturn` length earlier
                    reloaded <- expectRight "the book" =<< loadBook testKeys root testPeer
                    storedSnapshot appended `shouldBe` storedSnapshot reloaded
                    sameBook h root
                [] -> expectationFailure "no history"

    describe "NFR-SEC-016 FR-VER-006 壊れた Pack" $ around withTempDir $ do
        it "refuses an altered object in a pack, and is repaired by a sound loose file" \root -> do
            h <- savedHistory root
            files <- looseContents root
            _ <- packLoose (length files) root
            pack <- onlyPack root
            bytes <- readStrict pack
            BS.writeFile pack (BS.init bytes <> BS.singleton (BS.last bytes + 1))
            unhealthy root
            let
                newest = drop (length files - 1) (sortOn (\(i, _, _) -> i) files)
            length newest `shouldBe` 1
            for_ newest \(_, file, original) -> writeLoose file original
            sameBook h root
            -- 直すために置いたファイルは、次にまとめるときにも消さない
            packLoose 1 root `shouldReturn` True
            sameBook h root
        it "refuses a pack that is cut short and a pack that is missing" \root -> do
            _ <- savedHistory root
            _ <- packLoose 3 root
            packs <- packFiles root
            length packs `shouldSatisfy` (> 0)
            for_ (take 1 packs) \pack -> do
                bytes <- readStrict pack
                BS.writeFile pack (BS.init bytes)
                unhealthy root
                removeFile pack
                unhealthy root
    where
        decoded = decodePack . LBS.toStrict . encodePack
        shouldSatisfyP value p = counterexample (show value) (p value)


someObjects :: Gen [(UUID, ByteString)]
someObjects = do
    n <- choose (1, 8)
    ids <- replicateM n (UUID.fromWords64 <$> arbitrary <*> arbitrary)
    bodies <- replicateM n (BS.pack <$> arbitrary)
    pure (Map.toList (Map.fromList (zip ids bodies)))


-- | 最後の 1 件だけが 'largeObject' より大きい履歴。
largeLast :: IO History
largeLast = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ ["事実", T.replicate (fromIntegral largeObject) "a"] \description ->
        commit r "record fact" \e s ->
            recordFact
                e
                s
                (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")


savedHistory :: FilePath -> IO History
savedHistory root = do
    h <- closingHistory
    saveHistory root h
    pure h


-- | すべての経路（証明を使う読込と、使わない読込）で、元の履歴と同じ帳簿が読める。
sameBook :: History -> FilePath -> Expectation
sameBook h root = for_ [loadBook, loadBookFull] \load -> do
    stored <- expectRight "the book" =<< load testKeys root testPeer
    reportProblems (storedReport stored) `shouldBe` []
    Map.keys (storedTxs stored) `shouldBe` sort (map (txId . fst) (historyTxs h))
    storedState stored `shouldBe` historyState h


-- | 読めないか、更新を拒む異常として報告する。
unhealthy :: FilePath -> Expectation
unhealthy root =
    loadBook testKeys root testPeer >>= \case
        Left _ -> pure ()
        Right stored -> reportProblems (storedReport stored) `shouldSatisfy` (not . null)


-- | 同期から見えるオブジェクトの ID とバイト列。
everyObject :: FilePath -> IO [(UUID, ByteString)]
everyObject root = do
    ids <- syncInventory root
    catMaybes <$> traverse (\i -> fmap (i,) <$> syncObjectBytes root i) ids


looseContents :: FilePath -> IO [(UUID, FilePath, ByteString)]
looseContents root = do
    files <- mapMaybe (\(i, f) -> (,f) <$> i) <$> objectFiles root
    traverse (\(i, f) -> (i,f,) <$> readStrict f) files


writeLoose :: FilePath -> ByteString -> IO ()
writeLoose file bytes = do
    createDirectoryIfMissing True (takeDirectory file)
    BS.writeFile file bytes


onlyPack :: FilePath -> IO FilePath
onlyPack root =
    packFiles root >>= \case
        [pack] -> pure pack
        packs -> fail ("expected one pack, found " <> show (length packs))
