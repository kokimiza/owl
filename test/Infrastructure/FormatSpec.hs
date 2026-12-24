{- | 保存形式の固定（設計書 9.17.1・9.17.7、DR-041）。

@docs/data-format/@ の三つのファイルを、公開する形式の見本と照合する：

* @events.txt@：イベントから辿れるすべての型の構成子・欄・欄の型。名前と並びの変更に気づくため
* @events.jsonl@：イベントの種類ごとの、実際のバイト列。符号化の変更に気づくため
* @vectors.json@：署名・暗号化・ハッシュ・鍵の包装・復旧パッケージの例。別の実装が照合するため

往復のテストは、符号化と復号が同時に変わっても通る。ここではファイルに固定したバイト列と比べる。

形式を意図して変えたときは、版を上げるかを決めたうえで、環境変数 @OWL_WRITE_FORMAT@ に値を入れてテストを実行し、
書き直されたファイルの差分を確かめる。@events.jsonl@ は、まだ例のない種類だけを足す（既にある行を変えるには、その行を消す）。
-}
module Infrastructure.FormatSpec (spec) where

import Control.Monad (when)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), eitherDecodeStrict, object, toJSON, (.=))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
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
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (TxDigest, digestHex, sha256, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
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
import Support.JsonMutation (fieldMutations)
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
                <> case (shapeFields s, map show (shapeArguments s)) of
                    (_, []) -> ""
                    ([], arguments) -> " " <> intercalate ", " arguments
                    (names, arguments) -> " {" <> intercalate ", " (zipWith (\n t -> n <> " : " <> t) names arguments) <> "}"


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


spec :: Spec
spec = do
    describe "DR-041 DR-043 イベントの形式の見本" $ beforeAll prepareEvents do
        it "reads every published event and writes it back as the same bytes" \_ -> do
            published <- fileLines eventsPath
            length published `shouldSatisfy` (> 150)
            for_ published \line -> do
                event <- expectRight "the event" (eitherDecodeStrict line)
                decoded <- expectRight (BC.unpack line) (bodyWithEvent event >>= decodeTxBody)
                reencoded <-
                    expectRight
                        "the encoded event"
                        (encodeTxBody (const Nothing) (uuidOf 1) (Epoch 1) (bodyHeader decoded) (bodyEvents decoded))
                -- 固定した行と、いまの符号化
                Right reencoded `shouldBe` bodyWithEvent event
                LBS.toStrict (canonicalJson event) `shouldBe` line
        it "publishes an example of every kind of event" \_ -> do
            published <- fileLines eventsPath
            current <- currentSamples
            let
                tags = [tag | line <- published, Right event <- [eitherDecodeStrict line], Just tag <- [eventTag event]]
            tags `shouldBe` Map.keys (Map.fromList [(t, ()) | t <- tags])
            tags `shouldBe` Map.keys current
        it "publishes every type, constructor and field an event can hold" \_ -> do
            published <- fileLines schemaPath
            current <- schemaLines
            length published `shouldSatisfy` (> 300)
            published `shouldBe` current

    describe "DR-041 DR-050 DR-051 署名と暗号化の例" $ beforeAll prepareVectors do
        it "opens the signed transaction, its values and its digest" \_ -> do
            v <- vectors
            (sealed, body) <- openVector v "tx"
            sealedCount sealed `shouldSatisfy` (> 0)
            digestHex (sha256 (LBS.toStrict (canonicalJson (signedBody sealed))) :: TxDigest)
                `shouldBeText` textAt "tx.txDigest" v
            decoded <- expectRight "the transaction" (decodeTxBody body)
            bodyEvents decoded `shouldSatisfy` (not . null)
        it "opens the merge, which carries no signature, and the attestation that names its digest" \_ -> do
            v <- vectors
            (_, body) <- openVector v "mergeTx"
            (_, attested) <- openVector v "attestation"
            merge <- expectRight "the merge" (decodeTxBody body)
            attestation <- expectRight "the attestation" (decodeMergeAttestation attested)
            attestedMerge attestation `shouldBe` txId (bodyHeader merge)
            digestHex (attestedDigest attestation) `shouldBeText` textAt "mergeTx.txDigest" v
        it "opens the manifest and derives its hash" \_ -> do
            v <- vectors
            (_, body) <- openVector v "manifest"
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            manifest <- expectRight "the manifest" (decodeManifest (Id repository) body)
            digestHex (hashOf (Id repository) manifest) `shouldBeText` textAt "manifest.manifestHash" v
        it "signs the same body to the same bytes" \_ -> do
            v <- vectors
            CryptoPassed secret <- Ed.secretKey <$> (textAt "signingSeed" v >>= unhex @ByteString)
            hex (Ed.toPublic secret) `shouldBeText` textAt "signingPublic" v
            wrapped <- textAt "keyEnvelope.object" v
            keyEnvelope <-
                expectRight "the key envelope" (eitherDecodeStrict (TE.encodeUtf8 wrapped) >>= decodeKeyEnvelope)
            signBody secret "KeyEnvelope" (envelopeBody keyEnvelope)
                `shouldBe` Right (envelopeSignature keyEnvelope)
        it "NFR-SEC-010 unwraps the distributed key with the recipient's private key" \_ -> do
            v <- vectors
            wrapped <- textAt "keyEnvelope.object" v
            e <-
                expectRight "the key envelope" (eitherDecodeStrict (TE.encodeUtf8 wrapped) >>= decodeKeyEnvelope)
            CryptoPassed private <-
                X25519.secretKey <$> (textAt "keyEnvelope.recipientPrivate" v >>= unhex @ByteString)
            let
                Id recipient = envelopeRecipient e
                target = WrapTarget (envelopeRepository e) (envelopePurpose e) (envelopeVersion e) recipient
            unwrapped <- expectRight "the key" (unwrapKey private target (envelopeWrapped e))
            hex unwrapped `shouldBeText` textAt "keyEnvelope.unwrapped" v
        it "9.8.5 opens the recovery package with the recovery code" \_ -> do
            v <- vectors
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            code <-
                expectRight "the code" . readRecoveryCode . TE.encodeUtf8 =<< textAt "recoveryPackage.code" v
            package <- textAt "recoveryPackage.package" v >>= unhex
            keys <- memoryKeyStore
            recoverKeys keys repository (uuidOf 30) code package `shouldReturn` Right ()
            for_ [(RootKey, "root"), (DataKey 1, "dek"), (EvidenceKey 1, "eek")] \(slot, name) -> do
                key <-
                    readKey keys repository (uuidOf 30) slot >>= either (fail . show) (expectJust "the recovered key")
                hex key `shouldBeText` textAt ("recoveryPackage." <> name) v
        it "DR-043 rejects an unknown or missing field in every object" \_ -> do
            v <- vectors
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            wrapped <-
                textAt "keyEnvelope.object" v
                    >>= expectRight "the key envelope" . eitherDecodeStrict . TE.encodeUtf8
            manifest <- snd <$> openVector v "manifest"
            attestation <- snd <$> openVector v "attestation"
            let
                accepted decode value = [place | (place, changed) <- fieldMutations value, Right _ <- [decode changed]]
            length (fieldMutations manifest) `shouldSatisfy` (> 10)
            accepted (fmap (const ()) . decodeManifest (Id repository)) manifest `shouldBe` []
            accepted (fmap (const ()) . decodeMergeAttestation) attestation `shouldBe` []
            accepted (fmap (const ()) . decodeKeyEnvelope) wrapped `shouldBe` []
    where
        prepareEvents = do
            update <- writing
            when update do
                published <- fileLines eventsPath
                current <- currentSamples
                let
                    kept =
                        Map.fromList
                            [ (tag, line)
                            | line <- published
                            , Right event <- [eitherDecodeStrict line]
                            , Just tag <- [eventTag event]
                            ]
                BS.writeFile eventsPath (BC.unlines (Map.elems (Map.union kept current)))
                schemaLines >>= BS.writeFile schemaPath . BC.unlines
        prepareVectors = do
            update <- writing
            exists <- doesFileExist vectorsPath
            when (update && not exists) (newVectors >>= LBS.writeFile vectorsPath . pretty)
        pretty = (<> "\n") . canonicalJson
