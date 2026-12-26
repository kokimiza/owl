-- | Format のテストに共通の材料。
module Infrastructure.Format.Fixture
    ( eventsPath
    , schemaPath
    , vectorsPath
    , writing
    , fileLines
    , bodyWithEvent
    , at
    , uuidOf
    , eventTag
    , currentSamples
    , schemaLines
    , hex
    , unhex
    , textAt
    , exampleKey
    , exampleRecoveryCode
    , newVectors
    , vectors
    , openVector
    , shouldBeText
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), eitherDecodeStrict, object, toJSON, (.=))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Data (Proxy (..), typeRep)
import Data.Foldable (toList)
import Data.List (intercalate, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import Test.Hspec

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent)
import Domain.Management
    ( AllocationPresentation (..)
    , AllocationVersion (..)
    , BasisKind (..)
    , BudgetCellKey (..)
    )
import Domain.Management.Tags (emptyLineTags, mkPeriodKey)
import Domain.Reporting (Contributions)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (TxDigest, digestHex, sha256, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), LineId)
import Domain.Shared.Money (Money)
import Infrastructure.ActorTxSpec (actorEventSamples)
import Infrastructure.Codec
import Infrastructure.Codec.Redactable
import Infrastructure.Crypto
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery
import Infrastructure.Store.KeyEnvelope
import Infrastructure.Store.Manifest
import Infrastructure.Store.MergeAttestation
import Support.Fixtures (expectJust, expectRight, mkId)
import Support.History
import Support.ManagementFixtures (allocationEvent, budgetEvent)
import Support.Store (memoryKeyStore)
import Support.TypeWalk

import Infrastructure.Crypto.Envelope qualified as Envelope


eventsPath, schemaPath, vectorsPath :: FilePath
eventsPath = "docs/data-format/events.jsonl"
schemaPath = "docs/data-format/events.txt"
vectorsPath = "docs/data-format/vectors.json"


writing :: IO Bool
writing = isJust <$> lookupEnv "OWL_WRITE_FORMAT"


-- | ファイルの行（まだなければ空）。
fileLines :: FilePath -> IO [ByteString]
fileLines path = do
    exists <- doesFileExist path
    if exists then BC.lines <$> BS.readFile path else pure []


-- * イベントの見本


-- | 見本の行を読むための、イベントのほかは固定した Tx。
bodyWithEvent :: Value -> Either String Value
bodyWithEvent event = case encodeTxBody (const Nothing) (uuidOf 1) (Epoch 1) header [] of
    Right (Object o) -> Right (Object (KeyMap.insert "events" (toJSON [event]) o))
    _ -> Left "固定の Tx を作れない"
    where
        header = TxHeader (Id (uuidOf 2)) (Id (uuidOf 3)) Genesis (declaredUser "owner") at


at :: UTCTime
at = UTCTime (fromGregorian 2027 3 1) 0


uuidOf :: Int -> UUID
uuidOf n = UUID.fromWords64 0x0197000000007000 (0x8000000000000000 + fromIntegral n)


eventTag :: Value -> Maybe (Text, Text)
eventTag event = do
    Object o <- Just event
    String outer <- KeyMap.lookup "tag" o
    inner <-
        KeyMap.lookup "contents" o >>= \case
            String t -> Just t
            Object c | Just (String t) <- KeyMap.lookup "tag" c -> Just t
            _ -> Nothing
    pure (outer, inner)


-- | いまの符号化で作った、イベントの種類ごとの最初の例（正規化 JSON）。
currentSamples :: IO (Map (Text, Text) ByteString)
currentSamples = do
    rich <- richHistory
    closing <- closingHistory
    month <- expectJust "the period" (mkPeriodKey 2026 4)
    let
        events =
            concatMap (toList . snd) (historyTxs rich <> historyTxs closing)
                <> actorEventSamples
                <> management month
    bodies <-
        expectRight "the encoded events" (encodeTxBody (const Nothing) (uuidOf 1) (Epoch 1) header events)
    case bodies of
        Object o
            | Just (Array es) <- KeyMap.lookup "events" o ->
                pure
                    ( Map.fromListWith
                        (\_ first -> first)
                        [(tag, LBS.toStrict (canonicalJson e)) | e <- toList es, Just tag <- [eventTag e]]
                    )
        _ -> fail "events がない"
    where
        header = TxHeader (Id (uuidOf 2)) (Id (uuidOf 3)) Genesis (declaredUser "owner") at
        management month =
            [ budgetEvent (mkId 900) "当初" [(BudgetCellKey (mkId 901) month emptyLineTags, 120000)]
            , allocationEvent
                (mkId 902)
                AllocationVersion {
                    avName = "家賃"
                    , avEffectiveFrom = fromGregorian 2026 4 1
                    , avSourceAccount = mkId 901
                    , avSourceTags = emptyLineTags
                    , avTargets = pure emptyLineTags
                    , avBasis = SalesBasis
                    , avPresentation = SameLineAllocation
                    }
            ]


-- * 型の一覧


-- | @型.構成子 {欄 : 型, …}@。名前の順。
schemaLines :: IO [ByteString]
schemaLines = do
    (shapes, unwalked) <-
        reachableShapes [Sample (sample :: DomainEvent) | sample <- take 1 actorEventSamples]
    unwalked `shouldBe` []
    pure (sort [TE.encodeUtf8 (T.pack (line s)) | s <- shapes, shapeConstructor s /= ":|"])
    where
        line s =
            -- モジュールの名前は形式ではない（移しても保存する形は変わらない）
            T.unpack (snd (T.breakOnEnd "." (T.pack (shapeType s))))
                <> "."
                <> shapeConstructor s
                <> case (shapeFields s, map written (shapeArguments s)) of
                    (_, []) -> ""
                    ([], arguments) -> " " <> intercalate ", " arguments
                    (names, arguments) -> " {" <> intercalate ", " (zipWith (\n t -> n <> " : " <> t) names arguments) <> "}"
        -- 詰めた持ち方は形式ではない（列として保存する）
        written argument
            | argument == typeRep (Proxy @Contributions) = show (typeRep (Proxy @[(LineId, Money)]))
            | otherwise = show argument


-- * 照合の例


hex :: BA.ByteArrayAccess a => a -> Text
hex = TE.decodeUtf8 . convertToBase Base16


unhex :: BA.ByteArray a => Text -> IO a
unhex = either fail pure . convertFromBase Base16 . TE.encodeUtf8


textAt :: Text -> Value -> IO Text
textAt path value = case go (T.splitOn "." path) value of
    Just (String t) -> pure t
    _ -> fail ("例にない：" <> T.unpack path)
    where
        go (k : ks) (Object o) = KeyMap.lookup (Key.fromText k) o >>= go ks
        go [] v = Just v
        go _ _ = Nothing


-- | 例のための鍵。秘密ではない（公開する文書に載せる）。
exampleKey :: Int -> ScrubbedBytes
exampleKey n = BA.convert (BS.pack (map fromIntegral [n .. n + 31]))


exampleRecoveryCode :: ByteString
exampleRecoveryCode = BC.unwords (replicate 23 "abandon" <> ["art"])


-- | 例を作る。nonce・ソルト・使い捨ての鍵は乱数なので、作り直すと値が変わる。
newVectors :: IO Value
newVectors = do
    CryptoPassed signing <- pure (Ed.secretKey (exampleKey 64))
    CryptoPassed recipientSecret <- pure (X25519.secretKey (exampleKey 96))
    let
        repository = uuidOf 2
        peer = uuidOf 1
        dek = exampleKey 0
        sealAs n kind body =
            Envelope.encryptObject
                (Envelope.Header (uuidOf n) repository 1)
                dek
                signing
                kind
                (signedBody body)
                (sealedValues body)
                >>= either fail pure
        described kind body bytes =
            [ "kind" .= (kind :: Text)
            , "envelope" .= hex bytes
            , "body" .= TE.decodeUtf8 (LBS.toStrict (canonicalJson (signedBody body)))
            , "objectHash" .= digestHex (sha256 bytes :: TxDigest)
            ]
        digestOf body = sha256 (LBS.toStrict (canonicalJson body)) :: TxDigest
    rich <- richHistory
    seed <- newSaltSeed
    -- 抹消できる値を持つ最初の Tx
    let
        candidates =
            [ sealBody seed body
            | (header, events) <- historyTxs rich
            , Right body <-
                [ encodeTxBody
                    (const (Just (sha256Text "parent")))
                    peer
                    (Epoch 1)
                    header {txBook = Id repository}
                    (toList events)
                ]
            , sealedCount (sealBody seed body) > 0
            ]
    tx <- case candidates of
        first : _ -> pure first
        [] -> fail "抹消できる値を持つ Tx がない"
    txBytes <- sealAs 10 "Tx" tx
    let
        mergeHeader =
            TxHeader
                (Id repository)
                (Id (uuidOf 11))
                (Merges (Id (uuidOf 20) :| [Id (uuidOf 21)]) [Id (uuidOf 20), Id (uuidOf 21)])
                (declaredUser "owner")
                at
    merge <-
        expectRight
            "the merge body"
            (encodeTxBody (Just . digestOf . toStored) UUID.nil (Epoch 1) mergeHeader [])
    mergeBytes <- sealAs 11 "Tx" (plainBody merge)
    let
        attestation =
            encodeMergeAttestation
                MergeAttestation {
                    attestedBook = Id repository
                    , attestingPeer = peer
                    , attestingEpoch = Epoch 1
                    , attestedMerge = Id (uuidOf 11)
                    , attestedDigest = digestOf merge
                    , attestedAt = at
                    }
        manifest =
            Manifest {
                manifestPeer = peer
                , manifestEpoch = Epoch 1
                , manifestSeq = 2
                , manifestPrevious = Just (sha256 "previous")
                , manifestTips = Map.fromList [(Id (uuidOf 11), digestOf merge)]
                , manifestTxCount = 3
                , manifestCreatedAt = at
                }
        manifestBody = encodeManifest (Id repository) manifest
    attestationBytes <- sealAs 12 "Attestation" (plainBody attestation)
    manifestBytes <- sealAs 13 "Manifest" (plainBody manifestBody)
    wrapped <-
        wrapKey (X25519.toPublic recipientSecret) (WrapTarget repository DEK 1 (uuidOf 4)) dek
            >>= either fail pure
    let
        unsigned =
            KeyEnvelope {
                envelopeRepository = repository
                , envelopeOrganization = Id (uuidOf 5)
                , envelopeRecipient = Id (uuidOf 4)
                , envelopePurpose = DEK
                , envelopeVersion = 1
                , envelopeWrapper = Id peer
                , envelopeEpoch = Epoch 1
                , envelopeWrapped = wrapped
                , envelopeSignature = ""
                }
    signature <-
        expectRight "the key envelope signature" (signBody signing "KeyEnvelope" (envelopeBody unsigned))
    code <- expectRight "the recovery code" (readRecoveryCode exampleRecoveryCode)
    keys <- memoryKeyStore
    package <- initializeKeys keys repository peer code >>= either fail pure
    let
        held slot = readKey keys repository peer slot >>= either (fail . show) (expectJust "the key")
    root <- held RootKey
    packagedDek <- held (DataKey 1)
    packagedEek <- held (EvidenceKey 1)
    pure
        ( object
            [ "note" .= ("Example keys for checking an implementation. Never use them for real data." :: Text)
            , "repository" .= UUID.toText repository
            , "peer" .= UUID.toText peer
            , "dek" .= hex dek
            , "signingSeed" .= hex (exampleKey 64)
            , "signingPublic" .= hex (Ed.toPublic signing)
            , "tx" .= object (described "Tx" tx txBytes <> ["txDigest" .= digestHex (digestOf (signedBody tx))])
            , "mergeTx"
                .= object (described "Tx" (plainBody merge) mergeBytes <> ["txDigest" .= digestHex (digestOf merge)])
            , "attestation" .= object (described "Attestation" (plainBody attestation) attestationBytes)
            , "manifest"
                .= object
                    ( described "Manifest" (plainBody manifestBody) manifestBytes
                        <> ["manifestHash" .= digestHex (hashOf (Id repository) manifest)]
                    )
            , "keyEnvelope"
                .= object
                    [ "recipientPrivate" .= hex (exampleKey 96)
                    , "object"
                        .= TE.decodeUtf8
                            (LBS.toStrict (canonicalJson (encodeKeyEnvelope unsigned {envelopeSignature = signature})))
                    , "unwrapped" .= hex dek
                    ]
            , "recoveryPackage"
                .= object
                    [ "code" .= TE.decodeUtf8 exampleRecoveryCode
                    , "package" .= hex package
                    , "root" .= hex root
                    , "dek" .= hex packagedDek
                    , "eek" .= hex packagedEek
                    ]
            ]
        )


-- | 形式の公開の例。
vectors :: IO Value
vectors = BS.readFile vectorsPath >>= either fail pure . eitherDecodeStrict


-- | 例の封をしたオブジェクトを開き、種類・本文のバイト列・署名を確かめて返す。
openVector :: Value -> Text -> IO (SealedBody, Value)
openVector v name = do
    repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
    dek <- textAt "dek" v >>= unhex
    CryptoPassed public <- Ed.publicKey <$> (textAt "signingPublic" v >>= unhex @ByteString)
    bytes <- textAt (name <> ".envelope") v >>= unhex
    kind <- textAt (name <> ".kind") v
    body <- TE.encodeUtf8 <$> textAt (name <> ".body") v
    digestHex (sha256 bytes :: TxDigest) `shouldBeText` textAt (name <> ".objectHash") v
    contents <-
        expectRight "the opened object" (Envelope.openObject repository Nothing dek bytes) >>= \case
            Envelope.SignedObject _ _ _ verify -> expectRight "the verified object" (verify public)
            Envelope.UnsignedObject contents -> pure contents
    Envelope.contentsKind contents `shouldBe` kind
    Envelope.contentsBodyBytes contents `shouldBe` body
    let
        sealed = SealedBody (Envelope.contentsBody contents) (Envelope.contentsValues contents)
    filled <- expectRight "the values" (fillBody sealed)
    pure (sealed, filledBody filled)


shouldBeText :: Text -> IO Text -> Expectation
shouldBeText actual expected = expected >>= (actual `shouldBe`)
