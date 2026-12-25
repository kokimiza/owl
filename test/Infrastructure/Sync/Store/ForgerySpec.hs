-- | Quarantine の検証（FR-SYN-005、NFR-SEC-014）のテスト。
module Infrastructure.Sync.Store.ForgerySpec (spec) where

import Data.Aeson (Value (..))
import Data.Bits (xor)
import Data.List (unsnoc)
import System.FilePath ((</>))
import Test.Hspec
import Test.QuickCheck
    ( checkCoverage
    , chooseInt
    , cover
    , elements
    , forAll
    , ioProperty
    , isSuccess
    , maxSuccess
    , quickCheckWithResult
    , stdArgs
    , (.&&.)
    , (===)
    )

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book hiding (createBook)
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.MergeAttestation (MergeAttestation (..), encodeMergeAttestation)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..))
import Infrastructure.Sync.Store
import Infrastructure.Sync.Store.Fixture
import Support.Fixtures (expectJust, lastOf, mkId)
import Support.Store (otherPeer, registerTestKeys, sealObject, testKeys, testPeer)
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "P-19 FR-SYN-005 NFR-SEC-014 Quarantine の検証" do
        it "promotes exactly the valid objects and quarantines every one-point corruption" \root -> do
            h <- smallHistory
            let
                txs = take 3 (recordedTxs h)
            (base, (candidateHeader, candidateEvents)) <- expectJust "three recorded Txs" (unsnoc txs)
            let
                book = txBook candidateHeader
                -- 受信する側の帳簿：最後の Tx を足す前の写し（TxDigest は保存のたびに変わるので、作り直さずに写す）
                prepared = root </> "prepared"
                origin = root </> "origin"
            saveAll origin base
            copyDirectory origin prepared
            (previous, _) <- lastOf "the base Txs" base
            append origin [txId previous] (candidateHeader, candidateEvents)
            source <- loaded origin
            candidate <- expectJust "the candidate" (Map.lookup (txId candidateHeader) (storedTxs source))
            candidateBytes <- BS.readFile (objectPath origin (stxObject candidate))
            let
                digestOf t = stxDigest <$> Map.lookup t (storedTxs source)
                bodyFor peer epoch header events =
                    either (fail . show) pure (encodeTxBody digestOf peer epoch header events)
                sealAs signer oid kind body =
                    sealObject testKeys signer oid book kind body
                sealedTx oid body = (oid,) . LBS.toStrict <$> sealAs testPeer oid "Tx" body
                candidateDigest = stxDigest candidate
                attestationTo tx digest author epoch =
                    encodeMergeAttestation
                        MergeAttestation {
                            attestedBook = book
                            , attestingPeer = author
                            , attestingEpoch = epoch
                            , attestedMerge = tx
                            , attestedDigest = digest
                            , attestedAt = txRecordedAt candidateHeader
                            }
                attestationBody = attestationTo (txId candidateHeader) candidateDigest
                withField k v = \case
                    Object fields -> Object (KeyMap.insert k v fields)
                    other -> other
                -- カテゴリごとの期待：昇格するか、Quarantine の理由
                expected = \case
                    0 -> Nothing
                    1 -> Just Malformed
                    3 -> Just ForeignRepository
                    4 -> Just ForeignRepository
                    5 -> Just InvalidSignature
                    6 -> Just AwaitingMembership
                    7 -> Just AwaitingKey
                    8 -> Just AwaitingParent
                    9 -> Just DagViolation
                    10 -> Just NonCanonical
                    11 -> Just UnsupportedVersion
                    12 -> Just EquivocationReason
                    13 -> Nothing
                    14 -> Just InvalidSignature
                    15 -> Just InvalidSignature
                    16 -> Just UnsupportedVersion
                    17 -> Just SchemaViolation
                    18 -> Just UnsupportedVersion
                    19 -> Just UnsupportedVersion
                    20 -> Just SchemaViolation
                    _ -> Just Malformed
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 20} $
                    checkCoverage $
                        forAll (elements ([0, 0, 0, 0, 13, 13, 13] <> [1 .. 20] :: [Int])) \category ->
                            forAll (chooseInt (0, 100000)) \n -> ioProperty do
                                Id name <- generateId
                                let
                                    recipient = root </> ("q-" <> UUID.toString name)
                                copyDirectory prepared recipient
                                canonicalBefore <- canonicalOf <$> loaded recipient
                                Id objectId <- generateId
                                validBody <- bodyFor testPeer (Epoch 1) candidateHeader candidateEvents
                                validBytes <- LBS.toStrict <$> sealAs testPeer objectId "Tx" validBody
                                (receiveId, bytes) <- case category of
                                    1 -> pure (objectId, BS.pack (map (fromIntegral . fromEnum) ("not an envelope " <> show n)))
                                    2 ->
                                        let
                                            (prefix, suffix) = BS.splitAt (n `mod` BS.length validBytes) validBytes
                                        in
                                            pure
                                                ( objectId
                                                , prefix
                                                    <> case BS.uncons suffix of
                                                        Just (byte, rest) -> BS.cons (byte `xor` 1) rest
                                                        Nothing -> suffix
                                                )
                                    3 -> do
                                        let
                                            foreignBook = Id (UUID.fromWords 9 9 9 (fromIntegral n + 1))
                                        registerTestKeys foreignBook
                                        sealed <-
                                            sealObject testKeys testPeer objectId foreignBook "Tx" validBody
                                        pure (objectId, LBS.toStrict sealed)
                                    4 -> do
                                        Id wrongId <- generateId
                                        pure (wrongId, validBytes)
                                    5 -> (objectId,) . LBS.toStrict <$> sealAs otherPeer objectId "Tx" validBody
                                    6 -> do
                                        body <- bodyFor testPeer (Epoch 99) candidateHeader candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    7 -> do
                                        body <-
                                            bodyFor
                                                (UUID.fromWords 7 7 7 (fromIntegral n + 1))
                                                (Epoch 1)
                                                candidateHeader
                                                candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    8 -> do
                                        let
                                            orphan =
                                                candidateHeader {
                                                    txId = mkId (9000 + n)
                                                    , txLink = Follows (mkId (8000 + n))
                                                    }
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (const (Just (sha256Text "親")))
                                                    testPeer
                                                    (Epoch 1)
                                                    orphan
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    9 -> do
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (\t -> Just (sha256Text (T.pack (show t) <> "改ざん")))
                                                    testPeer
                                                    (Epoch 1)
                                                    candidateHeader
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    -- 同じ日時の、正規形でない書き方
                                    10 -> do
                                        let
                                            respelled = case validBody of
                                                Object fields
                                                    | Just (String at) <- KeyMap.lookup "recordedAt" fields ->
                                                        String (T.dropEnd 1 at <> "+00:00")
                                                _ -> Null
                                        sealedTx objectId (withField "recordedAt" respelled validBody)
                                    11 -> sealedTx objectId (withField "format" (Number 99) validBody)
                                    12 -> do
                                        (existingHeader, _) <- lastOf "the base Txs" base
                                        body <- bodyFor testPeer (Epoch 1) existingHeader []
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    13 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    14 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs otherPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    15 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody UUID.nil (Epoch 1))
                                    16 -> sealedTx objectId (withField "extra" (Number 1) validBody)
                                    17 -> sealedTx objectId (withField "actor" Null validBody)
                                    18 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (withField "extra" (Number 1) (attestationBody testPeer (Epoch 1)))
                                    19 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (withField "format" (Number 99) (attestationBody testPeer (Epoch 1)))
                                    -- 正本にある Tx と同じ ID で、違う内容を確かめたとする記録
                                    20 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (attestationTo (txId previous) candidateDigest testPeer (Epoch 1))
                                    _ -> pure (stxObject candidate, candidateBytes)
                                promotion <-
                                    receiveObject testKeys recipient testPeer otherPeer receiveId bytes
                                        >>= either (fail . show) pure
                                items <- listQuarantine recipient
                                canonicalAfter <- canonicalOf <$> loaded recipient
                                attestations <-
                                    if category == 13
                                        then attestationFor testKeys recipient testPeer (txId candidateHeader)
                                        else pure []
                                let
                                    accepted = expected category == Nothing
                                    reasonOk = case (category, map quarantinedReason items) of
                                        -- 任意の 1 ビット反転は、壊れた場所で理由の種類が変わる
                                        (2, [Just _]) -> True
                                        (_, reasons) -> reasons == maybe [] (pure . Just) (expected category)
                                    canonicalOk = case category of
                                        0 -> canonicalAfter == canonicalOf source
                                        13 -> canonicalAfter == canonicalBefore && testPeer `elem` attestations
                                        _ -> canonicalAfter == canonicalBefore
                                pure
                                    $ cover 10 accepted "valid object"
                                    $ cover 50 (not accepted) "corrupted object"
                                    $ cover 5 (category `elem` [6, 7, 8]) "waiting for parent, key or membership"
                                    $ (promotedCount promotion === if accepted then 1 else 0)
                                        .&&. (reasonOk === True)
                                        .&&. (canonicalOk === True)
            result `shouldSatisfy` isSuccess
