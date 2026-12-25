-- | 保存オブジェクトの検証（設計書 9.2）と、この端末の検証の証明（9.13.1）、オブジェクトの一覧の契約。
module Infrastructure.Store.ObjectSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Bits (xor)
import Data.Foldable (for_, toList)
import Data.UUID.Types (UUID)
import System.Directory (createDirectoryIfMissing)
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, TxHeader (..))
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore (..), KeyStoreError (..), readKey)
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..))
import Infrastructure.Store.Layout (StoreError (..))
import Infrastructure.Store.Object
import Infrastructure.Store.Tx (appendTx, loadBook)
import Infrastructure.Sync.Store (QuarantineReason (AwaitingKey), syncInventory)
import Infrastructure.Sync.Store.Classify (unverifiedReason)
import Support.Fixtures (expectJust)
import Support.History (History (..), closingHistory)
import Support.Store (registerTestKeys, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.Crypto qualified as Crypto


book :: BookId
book = Id (UUID.fromWords64 0x0194d0aa5b1e7c3d 0x00000000000000ab)


objectId :: UUID
objectId = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x00000000000000cd


-- | 署名者の欄を持つ body。
bodyBy :: UUID -> Value
bodyBy author =
    object
        ["peer" .= author, "epoch" .= (1 :: Int), "note" .= ("内容" :: String), "amount" .= (12 :: Int)]


sealed :: Value -> IO BS.ByteString
sealed body = do
    registerTestKeys book
    either fail (pure . LBS.toStrict)
        =<< encodeObject testKeys testPeer objectId book "Tx" (plainBody body)


verified :: BS.ByteString -> IO VerifiedObject
verified bytes = verifyObject testKeys testPeer book (Just objectId) bytes >>= either (fail . show) pure


-- | 封をしたオブジェクトの平文を @change@ で書き換え、同じ鍵・同じ見出しで封をし直す（DEK を持つ者が作れるもの）。
resealed :: (Value -> Value) -> BS.ByteString -> IO BS.ByteString
resealed change bytes = do
    let
        Id repo = book
        -- 見出しは magic の行と見出しの行（AAD）。続いて nonce と暗号文
        (magic, afterMagic) = BC.break (== '\n') bytes
        (header, afterHeader) = BC.break (== '\n') (BS.drop 1 afterMagic)
        aad = magic <> "\n" <> header <> "\n"
        (nonce, cipher) = BS.splitAt 24 (BS.drop 1 afterHeader)
    dek <-
        readKey testKeys repo testPeer (DataKey 1) >>= either (fail . show) (expectJust "the data key")
    plain <- either fail pure (Crypto.open dek nonce aad cipher)
    value <- either fail pure (Aeson.eitherDecodeStrict plain)
    resealedBytes <- Crypto.seal dek aad (LBS.toStrict (canonicalJson (change value)))
    either fail (\(n, c) -> pure (aad <> n <> c)) resealedBytes


-- | 平文に余分な欄を足す（DEK を持つ者が作れる変種）。
withField :: Aeson.Key -> Value -> Value
withField name = \case
    Aeson.Object o -> Aeson.Object (KeyMap.insert name (Aeson.String "x") o)
    other -> other


-- | body の欄 @name@ の値を、署名はそのままで差し替える。
withBody :: Value -> Aeson.Key -> Value -> Value
withBody body name = \case
    Aeson.Object o -> Aeson.Object (KeyMap.insert "body" (withField name body) o)
    other -> other


withSignature :: Value -> Value -> Value
withSignature signature = \case
    Aeson.Object o -> Aeson.Object (KeyMap.insert "signature" signature o)
    other -> other


spec :: Spec
spec = describe "Infrastructure.Store.Object" $ do
    describe "9.2 検証したオブジェクト" $ do
        it "returns the canonical bytes of the body, whose SHA-256 is the TxDigest" $ do
            let
                body = bodyBy testPeer
            v <- sealed body >>= verified
            verifiedBodyBytes v `shouldBe` LBS.toStrict (canonicalJson body)
            verifiedBody v `shouldBe` body
            verifiedKind v `shouldBe` "Tx"
        it "attests exactly the bytes it verified" $ do
            bytes <- sealed (bodyBy testPeer)
            v <- verified bytes
            attestedFile (verifiedAttestation v) `shouldBe` sha256 bytes

    describe "9.11.6 読めない理由を種類で返す" $ do
        let
            failureOf keys expected bytes =
                either Just (const Nothing) <$> verifyObject keys testPeer book (Just expected) bytes
            headerAs header bytes =
                let
                    (magic, afterMagic) = BC.break (== '\n') bytes
                    (_, afterHeader) = BC.break (== '\n') (BS.drop 1 afterMagic)
                in
                    magic <> "\n" <> header <> afterHeader
            headerOf = BC.takeWhile (/= '\n') . BS.drop 1 . BC.dropWhile (/= '\n')
        it "tells an object of another ID, a missing key and an unreadable key store apart" $ do
            bytes <- sealed (bodyBy testPeer)
            failureOf testKeys UUID.nil bytes `shouldReturn` Just ForeignObject
            failureOf testKeys {fetchSecret = \_ -> pure (Right Nothing)} objectId bytes
                `shouldReturn` Just KeyNotHeld
            failureOf testKeys {fetchSecret = \_ -> pure (Left KeyStoreUnavailable)} objectId bytes
                `shouldReturn` Just KeyStoreUnreadable
        it "tells ciphertext that does not authenticate from a signature that does not match" $ do
            bytes <- sealed (bodyBy testPeer)
            (front, tag) <- expectJust "the last byte" (BS.unsnoc bytes)
            failureOf testKeys objectId (BS.snoc front (tag `xor` 1))
                >>= (`shouldSatisfy` \case Just (NotDecryptable _) -> True; _ -> False)
            changed <- resealed (withBody (bodyBy testPeer) "note") bytes
            failureOf testKeys objectId changed
                >>= (`shouldSatisfy` \case Just (SignatureRejected _) -> True; _ -> False)
        it
            "reports a newer format as newer even when its other fields are unknown, and a respelled header as not canonical"
            $ do
                bytes <- sealed (bodyBy testPeer)
                failureOf testKeys objectId (headerAs "{\"aead\":\"next/1\",\"format\":3}" bytes)
                    >>= (`shouldSatisfy` \case Just (NewerObject _) -> True; _ -> False)
                failureOf testKeys objectId (headerAs (headerOf bytes <> " ") bytes)
                    >>= (`shouldSatisfy` \case Just (NotCanonical _) -> True; _ -> False)
                failureOf testKeys objectId (headerAs "{}" bytes)
                    >>= (`shouldSatisfy` \case Just (BrokenObject _) -> True; _ -> False)
        it "never rejects an object for good only because the key store could not be read" $
            map unverifiedReason [KeyNotHeld, KeyStoreUnreadable] `shouldBe` [AwaitingKey, AwaitingKey]

    describe "9.13.1 この端末の検証の証明で、署名の検証を省いて読む" $ do
        it "reads the bytes of its attestation and gives the same contents as the verification" $ do
            bytes <- sealed (bodyBy testPeer)
            v <- verified bytes
            known <-
                decodeKnownObject testKeys testPeer book (Just objectId) (verifiedAttestation v) bytes
                    >>= either (fail . show) pure
            (verifiedKind known, verifiedBody known, verifiedBodyBytes known)
                `shouldBe` (verifiedKind v, verifiedBody v, verifiedBodyBytes v)
        it "refuses bytes other than those of its attestation, even when they decrypt" $ do
            bytes <- sealed (bodyBy testPeer)
            v <- verified bytes
            other <- resealed id bytes
            other `shouldNotBe` bytes
            decodeKnownObject testKeys testPeer book (Just objectId) (verifiedAttestation v) other
                >>= (`shouldSatisfy` either (const True) (const False))
            -- 検証すれば読める（証明がないものは検証する）
            verifyObject testKeys testPeer book (Just objectId) other
                >>= (`shouldSatisfy` either (const False) (const True))

    describe "9.2.2 平文の欄は body・kind・signature の三つだけ" $ do
        it
            "refuses an extra field in the plaintext, signed or not, wherever it sorts (no other TxDigest for the same Tx)"
            $ for_ [bodyBy testPeer, bodyBy UUID.nil] \body -> do
                bytes <- sealed body
                for_ ["a", "c", "extra", "note", "z"] \name -> do
                    variant <- resealed (withField name) bytes
                    verifyObject testKeys testPeer book (Just objectId) variant
                        >>= (`shouldSatisfy` either (const True) (const False))
        it "still reads the three fields it wrote" $
            for_ [bodyBy testPeer, bodyBy UUID.nil] \body -> do
                v <- sealed body >>= verified
                verifiedBodyBytes v `shouldBe` LBS.toStrict (canonicalJson body)

    describe "9.3.3 署名を持たないオブジェクト（統合 Tx）" $ do
        it "writes one fixed form of the signature field and reads it" $ do
            bytes <- sealed (bodyBy UUID.nil)
            v <- verified bytes
            verifiedBody v `shouldBe` bodyBy UUID.nil
        it "refuses any other form of the signature field for the same body (no malleable variants)" $ do
            bytes <- sealed (bodyBy UUID.nil)
            let
                variants =
                    [ object
                        [ "alg" .= ("ed25519/1" :: String)
                        , "peer" .= UUID.nil
                        , "epoch" .= (1 :: Int)
                        , "value" .= ("00" :: String)
                        ]
                    , object ["alg" .= ("none" :: String), "peer" .= UUID.nil, "value" .= ("" :: String)]
                    , object ["alg" .= ("other" :: String), "peer" .= UUID.nil]
                    , object ["peer" .= UUID.nil]
                    ]
            for_ variants \signature -> do
                variant <- resealed (withSignature signature) bytes
                verifyObject testKeys testPeer book (Just objectId) variant
                    >>= (`shouldSatisfy` either (const True) (const False))

    describe "9.6.1 オブジェクトの一覧：名前だけで選ぶ候補と、ファイル" $ do
        it
            "lists a folder with an object's name as a candidate but not as a file; loading names it as unreadable"
            $ withTempDir \root -> do
                h <- closingHistory
                let
                    txs = map (fmap toList) (historyTxs h)
                    first' = take 1 txs
                for_ first' \(header, events) -> do
                    registerTestKeys (txBook header)
                    appendTx testKeys root testPeer [] header events >>= either (fail . show) (const (pure ()))
                let
                    folderId = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x00000000000000ef
                    folder = objectPath root folderId
                createDirectoryIfMissing True folder
                candidates <- objectCandidates root
                lookup (Just folderId) candidates `shouldBe` Just folder
                files <- objectFiles root
                lookup (Just folderId) files `shouldBe` Nothing
                length files `shouldBe` 1
                -- 読込は壊れたオブジェクトとして名指しする（書込の失敗の案内にしない）
                loadBook testKeys root testPeer
                    >>= ( `shouldSatisfy`
                            \case
                                Left (Unreadable path _) -> path == folder
                                _ -> False
                        )
                -- 同期の目録は、持っていないオブジェクトを持っていると申告しない
                inventory <- syncInventory root
                folderId `elem` inventory `shouldBe` False
                length inventory `shouldBe` 1
