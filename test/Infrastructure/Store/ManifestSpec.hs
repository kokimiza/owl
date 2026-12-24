-- | Manifest の中断と巻き戻し（設計書 9.4.3・9.5.3）：書込の各段階で止まった帳簿、資格情報ストアの控え、他の端末が持つ自端末の Manifest。
module Infrastructure.Store.ManifestSpec (spec) where

import Control.Monad (filterM)
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.Word (Word64)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , listDirectory
    , removeDirectoryRecursive
    )
import System.FilePath (makeRelative, takeDirectory, takeFileName, (</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Domain.Book (BookId, TxHeader (..))
import Domain.Event (DomainEvent)
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore (..), KeyStoreError (..), writeCheckpoint)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), appendTx, loadBook, storedTips)
import Infrastructure.Sync.Store
    ( manifestReply
    , ownManifestBytes
    , receiveManifest
    , receiveManifestReply
    )
import Support.AppFixtures (purchaseContent)
import Support.Fixtures (expectJust, lastOf)
import Support.History (History (..), closingHistory, historyEnv)
import Support.Store
import Support.TempDir (copyDirectory, withTempDir)


type Saved = (TxHeader, [DomainEvent])


-- | 一台の端末：帳簿のフォルダと、控えを自分で持つ資格情報ストア。
data Fixture = Fixture {
    folder :: FilePath
    , credentials :: KeyStore
    , bookOf :: BookId
    , nextTxs :: [Saved]
    -- ^ まだ記録していない、続きの Tx
    }


-- | 最後の 3 件を残して記録した帳簿。
withBook :: (Fixture -> IO ()) -> IO ()
withBook test = withTempDir \root -> do
    keys <- deviceKeyStore
    h <- closingHistory
    let
        txs = map (fmap toList) (historyTxs h)
        (kept, rest) = splitAt (length txs - 3) txs
    (first', _) <- lastOf "a transaction" (take 1 txs)
    registerTestKeys (txBook first')
    let
        f = Fixture root keys (txBook first') rest
    for_ kept (record f)
    test f


load :: Fixture -> IO StoredBook
load f = loadBook (credentials f) (folder f) testPeer >>= either (fail . show) pure


-- | いまの末端に続けて記録し、新しい Manifest の番号を返す。
record :: Fixture -> Saved -> IO Word64
record f (header, events) = do
    tips <- storedTips <$> load f
    appendTx (credentials f) (folder f) testPeer tips header events
        >>= either (fail . show) (pure . fst)


rollbackOf :: Fixture -> IO (Maybe RollbackSign)
rollbackOf = fmap (reportRollback . storedReport) . load


numberOf :: Fixture -> IO Word64
numberOf f = manifestSeq . fst <$> (storedManifest <$> load f >>= expectJust "the manifest")


-- | フォルダを、記録のない場所からの読み直しも含めて、前の複製で置き換える。
rollBackTo :: FilePath -> Fixture -> IO ()
rollBackTo copy f = do
    removeDirectoryRecursive (folder f)
    copyDirectory copy (folder f)


filesUnder :: FilePath -> IO [FilePath]
filesUnder root = map (makeRelative root) <$> go root
    where
        go dir = do
            names <- map (dir </>) . sort <$> listDirectory dir
            dirs <- filterM doesDirectoryExist names
            nested <- concat <$> traverse go dirs
            pure (filter (`notElem` dirs) names <> nested)


-- | 控えの書込だけが失敗する資格情報ストア。
refusingCheckpoints :: KeyStore -> KeyStore
refusingCheckpoints keys = keys {storeSecret = \_ _ -> pure (Left KeyStoreUnavailable)}


spec :: Spec
spec = parallel do
    describe "9.5.3 書込の各段階で止まる" do
        it "keeps every committed transaction and suspects no rollback, wherever the save stopped" $ withBook \f ->
            withTempDir \previous -> do
                copyDirectory (folder f) previous
                stateBefore <- load f
                saved <- lastOf "the next Tx" (take 1 (nextTxs f))
                old <-
                    loadCheckpoint (credentials f) (bookOf f) testPeer >>= either fail (expectJust "the checkpoint")
                _ <- record f saved
                new <-
                    loadCheckpoint (credentials f) (bookOf f) testPeer >>= either fail (expectJust "the checkpoint")
                stateAfter <- load f
                existing <- filesUnder previous
                written <- filesUnder (folder f)
                let
                    objects = [file | file <- written, file `notElem` existing]
                    manifest = makeRelative (folder f) (manifestPath (folder f) testPeer)
                    seen = makeRelative (folder f) (seenFile (folder f))
                length objects `shouldBe` 1
                for_
                    [ ("before the object" :: String, [], old, stateBefore, 0)
                    , ("after the object", objects, old, stateAfter, 1)
                    , ("after the manifest", objects <> [manifest], old, stateAfter, 0)
                    , ("after the seen numbers", objects <> [manifest, seen], old, stateAfter, 0)
                    , ("after the checkpoint", objects <> [manifest, seen], new, stateAfter, 0)
                    ]
                    \(stage, durable, checkpoint, expected, unlisted) -> withTempDir \stopped -> do
                        copyDirectory previous stopped
                        for_ durable \file -> do
                            createDirectoryIfMissing True (takeDirectory (stopped </> file))
                            copyFile (folder f </> file) (stopped </> file)
                        keys <- deviceKeyStore
                        saveCheckpoint keys (bookOf f) testPeer checkpoint `shouldReturn` True
                        let
                            device = f {folder = stopped, credentials = keys}
                        found <- load device
                        (stage, storedState found == storedState expected) `shouldBe` (stage, True)
                        let
                            report = storedReport found
                        (stage, reportProblems report, reportRollback report, reportSeenLost report)
                            `shouldBe` (stage, [], Nothing, False)
                        (stage, length (reportPending report)) `shouldBe` (stage, unlisted)
                        -- 続きを記録でき、番号は進む
                        before' <- numberOf device
                        following <-
                            lastOf
                                "a following Tx"
                                (drop (if null durable then 0 else 1) (take (if null durable then 1 else 2) (nextTxs f)))
                        number <- record device following
                        (stage, number > before') `shouldBe` (stage, True)
                        settled <- storedReport <$> load device
                        (stage, reportPending settled, reportRollback settled) `shouldBe` (stage, [], Nothing)
        it "NFR-REL-001 reports a transaction as saved when only its manifest could not be written" $ withBook \f ->
            case nextTxs f of
                one : two : _ -> do
                    number <- numberOf f
                    -- Manifest の一時ファイルの場所をふさぐ
                    let
                        blocked = folder f </> ".owl" </> "tmp" </> takeFileName (manifestPath (folder f) testPeer)
                    createDirectoryIfMissing True blocked
                    record f one `shouldReturn` number
                    removeDirectoryRecursive blocked
                    reportPending . storedReport <$> load f `shouldReturn` [txId (fst one)]
                    record f two `shouldReturn` number + 1
                    stored <- load f
                    reportPending (storedReport stored) `shouldBe` []
                    all ((`Map.member` storedTxs stored) . txId . fst) [one, two] `shouldBe` True
                _ -> expectationFailure "history too short"

    describe "FR-SYN-007 9.4.3 資格情報ストアの控え" do
        it "detects that the whole folder was replaced by an older copy, and never reuses a number" $ withBook \f ->
            withTempDir \older -> case nextTxs f of
                one : two : three : _ -> do
                    copyDirectory (folder f) older
                    old <- numberOf f
                    _ <- record f one
                    newest <- record f two
                    rollbackOf f `shouldReturn` Nothing
                    rollBackTo older f
                    rollbackOf f `shouldReturn` Just (OlderThanSeen old newest)
                    -- 警告にとどめ、記録は止めない
                    record f one `shouldReturn` newest + 1
                    rollbackOf f `shouldReturn` Nothing
                    record f two `shouldReturn` newest + 2
                    record f three `shouldReturn` newest + 3
                    rollbackOf f `shouldReturn` Nothing
                _ -> expectationFailure "history too short"
        it "detects a manifest with the recorded number but other content" $ withBook \f -> do
            number <- numberOf f
            saveCheckpoint (credentials f) (bookOf f) testPeer (Checkpoint number (sha256 "another manifest"))
                `shouldReturn` True
            rollbackOf f `shouldReturn` Just (DiffersFromSeen number)
        it "checks that a manifest one number ahead follows the recorded one" $ withBook \f -> do
            (manifest, _) <- storedManifest <$> load f >>= expectJust "the manifest"
            previous <- expectJust "the previous hash" (manifestPrevious manifest)
            let
                behind = manifestSeq manifest - 1
            _ <- saveCheckpoint (credentials f) (bookOf f) testPeer (Checkpoint behind previous)
            rollbackOf f `shouldReturn` Nothing
            _ <-
                saveCheckpoint (credentials f) (bookOf f) testPeer (Checkpoint behind (sha256 "another manifest"))
            rollbackOf f `shouldReturn` Just (DiffersFromSeen (manifestSeq manifest))
        it "says it cannot tell when neither the folder nor the credential store remembers a number" $ withBook \f -> do
            keys <- deviceKeyStore
            BS.writeFile (seenFile (folder f)) ""
            report <- storedReport <$> load f {credentials = keys}
            (reportRollback report, reportSeenLost report) `shouldBe` (Nothing, True)
        it "says it cannot tell when the checkpoint is unreadable" $ withBook \f -> do
            let
                Id repository = bookOf f
            writeCheckpoint (credentials f) repository testPeer (BA.replicate 32 1)
                `shouldReturn` Left InvalidKeySize
            let
                broken =
                    (credentials f) {
                        fetchSecret = \name ->
                            if takeFileName name == "manifest"
                                then pure (Right (Just (BA.replicate 32 1)))
                                else fetchSecret (credentials f) name
                        }
            reportSeenLost . storedReport <$> load f {credentials = broken} `shouldReturn` True
        it "keeps recording when the checkpoint cannot be written, without a false warning" $ withBook \f -> do
            let
                device = f {credentials = refusingCheckpoints (credentials f)}
            for_ (nextTxs f) (record device)
            rollbackOf f `shouldReturn` Nothing
        it "reads back what it stored, up to the largest number" do
            keys <- deviceKeyStore
            book <- generateId
            loadCheckpoint keys book testPeer `shouldReturn` Right Nothing
            for_ [0, 1, 255, 256, maxBound] \number -> do
                let
                    checkpoint = Checkpoint number (sha256 "a manifest")
                saveCheckpoint keys book testPeer checkpoint `shouldReturn` True
                loadCheckpoint keys book testPeer `shouldReturn` Right (Just checkpoint)

    describe "FR-SYN-007 9.4.3 他の端末が持つ自端末の Manifest" do
        it "learns of a rollback of both the folder and the credential store from another device" $ withBook \f ->
            withTempDir \older -> case nextTxs f of
                one : two : _ -> do
                    copyDirectory (folder f) older
                    old <- numberOf f
                    oldCheckpoint <-
                        loadCheckpoint (credentials f) (bookOf f) testPeer >>= either fail (expectJust "the checkpoint")
                    _ <- record f one
                    newest <- record f two
                    withOther f \other -> do
                        rollBackTo older f
                        _ <- saveCheckpoint (credentials f) (bookOf f) testPeer oldCheckpoint
                        -- 端末だけでは分からない
                        rollbackOf f `shouldReturn` Nothing
                        reply <- replyOf other
                        hear f reply
                        rollbackOf f `shouldReturn` Just (OlderThanSeen old newest)
                        record f one `shouldReturn` newest + 1
                _ -> expectationFailure "history too short"
        it "suspects nothing when the other device holds the current or an earlier manifest" $ withBook \f ->
            withOther f \other -> do
                current <- replyOf other
                hear f current
                rollbackOf f `shouldReturn` Nothing
                next <- lastOf "the next Tx" (take 1 (nextTxs f))
                number <- record f next
                hear f current
                rollbackOf f `shouldReturn` Nothing
                loadCheckpoint (credentials f) (bookOf f) testPeer
                    `returnsSatisfying` either (const False) (any ((== number) . checkpointSeq))
        it "ignores evidence that this device did not sign, and malformed replies" $ withBook \f ->
            withOther f \other -> do
                (_, theirs) <-
                    ownManifestBytes (credentials other) (folder other) otherPeer >>= expectJust "their manifest"
                reply <- replyOf other
                let
                    framed witness =
                        BS.pack [0, 0, fromIntegral (BS.length theirs `div` 256), fromIntegral (BS.length theirs `mod` 256)]
                            <> theirs
                            <> witness
                -- 相手が自分で署名した Manifest を、この端末のものとして渡す
                hear f (framed theirs)
                hear f (framed "garbage")
                rollbackOf f `shouldReturn` Nothing
                for_ [BS.empty, BS.take 3 reply, BS.take 40 reply] \short ->
                    hear f short


-- | 同じ帳簿を持ち、この端末の Manifest を受け取った別の端末（'otherPeer'）。分岐する記録を一つ持つので、自分の Manifest もある。
withOther :: Fixture -> (Fixture -> IO ()) -> IO ()
withOther f test = withTempDir \root -> do
    keys <- deviceKeyStore
    copyDirectory (folder f) root
    stored <- load f
    c <-
        either
            (fail . show)
            pure
            ( recordFact
                (historyEnv 900)
                (storedState stored)
                (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
            )
    let
        other = f {folder = root, credentials = keys}
    _ <-
        appendTx keys root otherPeer (storedTips stored) (committedTx c) (toList (committedEvents c))
            >>= either (fail . show) pure
    (_, mine) <-
        ownManifestBytes (credentials f) (folder f) testPeer >>= expectJust "this device's manifest"
    receiveManifest keys root otherPeer testPeer mine `shouldReturn` Right True
    test other


-- | 別の端末が、この端末からの求めに答えるもの。
replyOf :: Fixture -> IO BS.ByteString
replyOf other =
    snd
        <$> (manifestReply (credentials other) (folder other) otherPeer testPeer >>= expectJust "a reply")


{- | 答えを受け取る。別の端末はこの帳簿の構成員に登録していないので、相手自身の Manifest は受け入れない（自端末の Manifest は
自分の署名だけで確かめる）。構成員どうしのやりとりは 'Infrastructure.Sync.MembersSpec' で確かめる。
-}
hear :: Fixture -> BS.ByteString -> Expectation
hear f reply =
    receiveManifestReply (credentials f) (folder f) testPeer otherPeer reply `shouldReturn` Right False


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)
