{- | 原本抹消証明の付帯物を署名・暗号化し、検証する（設計書 9.15.4、9.15.6）。

付帯物は Eyrie の採否に使わない。OWL は内容を検証してから保存し、開くたびに全件を検証する。
-}
module Infrastructure.Lineage.OriginalErasure
    ( OriginalErasureCodecError (..)
    , sealBodyFor
    , sealAttachment
    , locationErasedAttachment
    , appendSeal
    , appendLocationErased
    , checkErasureCheckpoint
    , initializeErasureCheckpoint
    , recordPeerReceipt
    , allPeersHaveSeals
    , peersWithoutSeals
    , loadOriginalErasure
    )
where

 import Control.Monad (filterM)
 import Crypto.Error (maybeCryptoError)
 import Data.Aeson (Value, object, (.:), (.=))
 import Data.Aeson.RFC8785 (encodeCanonical)
 import Data.Aeson.Types (parseEither)
 import Data.Bits (shiftL, (.|.))
 import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
 import Data.ByteString (ByteString)
 import Data.Foldable (foldl')
 import Data.List (sortOn)
 import Data.Word (Word64)
 import Eyrie
import Eyrie.Commit (KeyName, keyName, keyNameBytes)
import Eyrie.Format.Message (Attachment (..), Greeting (..), readGreeting)

 import Data.Aeson qualified as Aeson
 import Data.ByteArray qualified as BA
 import Data.ByteString qualified as BS
 import Data.ByteString.Builder qualified as Builder
 import Data.ByteString.Lazy qualified as LBS
 import Data.Map.Strict qualified as Map
 import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed
import Steady.Utf8 qualified as Utf8

 import Domain.Book (BookId, TxHeader (..))
 import Domain.Book.State (bookEvidence, bookMembership)
 import Domain.Event (DomainEvent (..))
 import Domain.Membership
     ( PeerId
     , findAllMembers
     , memberPeer
     , memberRevokedAt
     , memberSigningKey
     , memberSigningKeyBytes
     , validAt
     )
 import Domain.OriginalErasure
 import Domain.Redaction (RedactionEvent (..))
 import Domain.Shared.Digest
 import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..), Kind (KArtifact, KEvidence, KTx))
import Domain.Storage.Location (LocationId)
import Infrastructure.Codec.Stored (Stored (..), exactFields, settled, version)
import Infrastructure.Crypto
    ( deriveFromRecordKey
    , openBytes
    , sealBytes
     , signBody
     , verifyBody
     )
 import Infrastructure.Crypto.KeyStore
     ( KeySlot (SigningKey)
     , readCredential
     , readKey
     , writeCredential
     )
 import Infrastructure.Lineage.Chronicle (Chronicle (..))
 import Infrastructure.Lineage.KeyRing (Desk (..), heldKey)
 import Infrastructure.Lineage.Recording
    ( OpenLineage
    , attachRecordAttachments
    , recordAttachments
    , recordAttachmentsNamed
     , recordKeyNameFor
     )
 import Domain.Evidence qualified as Evidence
 data OriginalErasureCodecError


data OriginalErasureCodecError
    = ErasureAttachmentStoreFailure
    | ErasureAttachmentMalformed
    | ErasureKeyUnavailable
    | ErasureSigningKeyUnavailable
    | ErasureSignerNotMember
    | ErasureSignatureInvalid
    | ErasureWrongBook
    | ErasureSealDigestMismatch
    | ErasureDeclarationMismatch
    | ErasureStateConflict OriginalErasureError
    | ErasureCheckpointMissing
    | ErasureCheckpointMalformed
    | ErasureCheckpointBehind
    | ErasureCheckpointMismatch
    deriving stock (Eq, Show)


erasureKind :: T.Text
erasureKind = "owl/original-erasure/1"


-- | 論理本文から Seal ID を計算し、正規化した所在集合を持つ Seal を作る。
sealBodyFor
    :: BookId
    -> Word64
    -> Id 'KEvidence
    -> Id 'KArtifact
    -> ContentHash
    -> Id 'KTx
    -> TxDigest
    -> Set LocationId
     -> OriginalErasureSealBody
 sealBodyFor book sequenceNumber evidence artifact contentHash declaration declarationDigest locations =
     OriginalErasureSealBody
         ( sha256
             ( LBS.toStrict
                 ( encodeCanonical
                     ( logicalSealValue
                         book
                         sequenceNumber
                         evidence
                         artifact
                         contentHash
                         declaration
                         declarationDigest
                         locations
                     )
                 )
             )
         )
         sequenceNumber
         book
         evidence
         artifact
         contentHash
         declaration
         declarationDigest
         locations
 logicalSealValue

logicalSealValue
    :: BookId
    -> Word64
    -> Id 'KEvidence
    -> Id 'KArtifact
    -> ContentHash
    -> Id 'KTx
    -> TxDigest
    -> Set LocationId
    -> Value
logicalSealValue book sequenceNumber evidence artifact contentHash declaration declarationDigest locations =
    object
        [ "book" .= toStored book
        , "sequence" .= toStored sequenceNumber
        , "evidence" .= toStored evidence
        , "artifact" .= toStored artifact
        , "contentHash" .= toStored contentHash
        , "declarationTx" .= toStored declaration
        , "declarationDigest" .= toStored declarationDigest
        , "locations" .= toStored locations
        ]


sealAttachment
    :: Desk
    -> OpenLineage
    -> Chronicle
    -> OriginalErasureSeal
    -> IO (Either OriginalErasureCodecError Attachment)
sealAttachment desk lineage chronicle seal = do
    let
        body = erasureSealBody seal
        attestation = erasureSealAttestation seal
         membership = bookMembership (chronicled chronicle)
     if sealBook body /= deskBook desk
         then pure (Left ErasureWrongBook)
         else
             if erasureAttestedBy attestation /= deskPeer desk
                 then pure (Left ErasureSignerNotMember)
                 else
                     if maybe
                         True
                         (const False)
                         (validAt (erasureAttestedBy attestation) (erasureAttestedEpoch attestation) membership)
                         then pure (Left ErasureSignerNotMember)
                         else
                             if sealId body
                                 /= sealId
                                     ( sealBodyFor
                                         (sealBook body)
                                         (sealSequence body)
                                         (sealEvidence body)
                                         (sealArtifact body)
                                         (sealContentHash body)
                                         (sealDeclarationTx body)
                                         (sealDeclarationDigest body)
                                         (sealLocations body)
                                     )
                                 then pure (Left ErasureSealDigestMismatch)
                                 else do
                                     validatePayload desk chronicle (ErasureSealPayload seal) >>= \case
                                         Left failure -> pure (Left failure)
                                         Right _ -> do
                                             signer <- signingSecret desk
                                             case signer of
                                                 Left failure -> pure (Left failure)
                                                 Right secret ->
                                                     let
                                                         payload = ErasureSealPayload seal
                                                         value = toStored payload
                                                     in
                                                         case signBody secret erasureKind value of
                                                             Left _ -> pure (Left ErasureSigningKeyUnavailable)
                                                             Right signature ->
                                                                 case verifySigner
                                                                     chronicle
                                                                     (erasureAttestedBy attestation)
                                                                     (erasureAttestedEpoch attestation)
                                                                     value
                                                                     signature of
                                                                     Left failure -> pure (Left failure)
                                                                     Right () -> encodePayload desk lineage (sealDeclarationTx body) value signature
 locationErasedAttachment

locationErasedAttachment
    :: Desk
    -> OpenLineage
    -> Chronicle
    -> OriginalErasureSealBody
    -> OriginalLocationErased
    -> IO (Either OriginalErasureCodecError Attachment)
locationErasedAttachment desk lineage chronicle body erased
    | sealId body /= erasedSealId erased = pure (Left ErasureDeclarationMismatch)
    | Set.notMember (erasedLocation erased) (sealLocations body) =
        pure (Left ErasureDeclarationMismatch)
    | locationErasedBy (erasedAttestation erased) /= deskPeer desk =
        pure (Left ErasureSignerNotMember)
     | validAt
         (locationErasedBy (erasedAttestation erased))
         (locationErasedEpoch (erasedAttestation erased))
         (bookMembership (chronicled chronicle))
         == Nothing =
         pure (Left ErasureSignerNotMember)
     | otherwise = do
         signer <- signingSecret desk
         case signer of
             Left failure -> pure (Left failure)
             Right secret -> do
                 let
                     value = toStored (ErasureLocationPayload erased)
                 case signBody secret erasureKind value of
                     Left _ -> pure (Left ErasureSigningKeyUnavailable)
                     Right signature ->
                         case verifySigner
                             chronicle
                             (locationErasedBy (erasedAttestation erased))
                             (locationErasedEpoch (erasedAttestation erased))
                             value
                             signature of
                             Left failure -> pure (Left failure)
                             Right () -> encodePayload desk lineage (sealDeclarationTx body) value signature

 appendSeal
     :: Desk
     -> OpenLineage
    -> OpenLineage
    -> Chronicle
    -> OriginalErasureSeal
    -> IO (Either OriginalErasureCodecError OpenLineage)
appendSeal desk lineage chronicle seal =
    loadOriginalErasure desk lineage chronicle >>= \case
        Left failure -> pure (Left failure)
        Right current ->
            checkErasureCheckpoint desk chronicle current >>= \case
                Left ErasureCheckpointMissing -> append current False
                Left failure -> pure (Left failure)
                Right trusted -> append trusted True
    where
        append current checkpointReady
            | sealSequence (erasureSealBody seal) /= nextSealSequence current =
                pure (Left (ErasureStateConflict SealSequenceGap))
            | otherwise =
                sealAttachment desk lineage chronicle seal >>= \case
                    Left failure -> pure (Left failure)
                    Right attachment ->
                        attachRecordAttachments lineage [attachment] >>= \case
                             Left _ -> pure (Left ErasureAttachmentStoreFailure)
                             Right updated ->
                                 if checkpointReady
                                     then
                                         loadOriginalErasure desk updated chronicle >>= \case
                                             Left failure -> pure (Left failure)
                                             Right latest ->
                                                 initializeErasureCheckpoint desk latest >>= \case
                                                     Left failure -> pure (Left failure)
                                                     Right () -> pure (Right updated)
                                     else pure (Right updated)

 appendLocationErased
     :: Desk
     -> OpenLineage
    -> OpenLineage
    -> Chronicle
    -> OriginalErasureSealBody
    -> OriginalLocationErased
    -> IO (Either OriginalErasureCodecError OpenLineage)
 appendLocationErased desk lineage chronicle body erased =
     locationErasedAttachment desk lineage chronicle body erased >>= \case
         Left failure -> pure (Left failure)
         Right attachment ->
             attachRecordAttachments lineage [attachment] >>= \case
                 Left _ -> pure (Left ErasureAttachmentStoreFailure)
                 Right updated -> pure (Right updated)
 encodePayload

encodePayload
    :: Desk
    -> OpenLineage
    -> Id 'KTx
    -> Value
    -> ByteString
    -> IO (Either OriginalErasureCodecError Attachment)
encodePayload desk lineage declaration value signature =
    recordKeyNameFor lineage declaration >>= \case
        Left _ -> pure (Left ErasureKeyUnavailable)
        Right Nothing -> pure (Left ErasureKeyUnavailable)
        Right (Just name) ->
            heldKey desk name >>= \case
                Left _ -> pure (Left ErasureKeyUnavailable)
                Right Nothing -> pure (Left ErasureKeyUnavailable)
                Right (Just raw) -> do
                    let
                        key = deriveFromRecordKey raw "owl/original-erasure/1"
                        plain =
                            LBS.toStrict . encodeCanonical $
                                object
                                    [ "format" .= (1 :: Int)
                                    , "payload" .= value
                                    , "signature" .= Utf8.decodeUtf8 (convertToBase Base16 signature)
                                    ]
                        aad = associatedData desk name
                    sealBytes key aad plain >>= \case
                        Left _ -> pure (Left ErasureAttachmentMalformed)
                        Right (nonce, ciphertext) ->
                            pure
                                ( Right
                                    ( Attachment
                                        erasureKind
                                        (keyNameBytes name <> nonce <> ciphertext)
                                    )
                                )


checkErasureCheckpoint
    :: Desk
    -> Chronicle
    -> OriginalErasureState
    -> IO (Either OriginalErasureCodecError OriginalErasureState)
checkErasureCheckpoint desk chronicle state = case (deskBook desk, deskPeer desk) of
    (Id book, Id peer) ->
        readCredential (deskStore desk) book peer checkpointLabel >>= \case
            Left _ -> pure (Left ErasureCheckpointMissing)
            Right Nothing
                | null (sealsOf state)
                    && length (findAllMembers (bookMembership (chronicled chronicle))) == 1 ->
                    initializeErasureCheckpoint desk state >>= \case
                        Left failure -> pure (Left failure)
                         Right () -> pure (Right state)
                 | otherwise -> pure (Left ErasureCheckpointMissing)
             Right (Just raw) ->
                 let
                     bytes = BA.convert raw
                 in
                     if BS.length bytes /= 72
                         then pure (Left ErasureCheckpointMalformed)
                         else do
                             let
                                 previousCount = decodeCount (BS.take 8 bytes)
                                 current = sealsInOrder state
                                 currentCount = fromIntegral (length current)
                                 previousDigest = BS.drop 8 bytes
                                 prefixDigest = checkpointDigest (take (fromIntegral previousCount) current)
                             if currentCount < previousCount
                                 then pure (Left ErasureCheckpointBehind)
                                 else
                                     if previousDigest /= prefixDigest
                                         then pure (Left ErasureCheckpointMismatch)
                                         else
                                             if currentCount > previousCount
                                                 then
                                                     initializeErasureCheckpoint desk state >>= \case
                                                         Left failure -> pure (Left failure)
                                                         Right () -> pure (Right state)
                                                 else pure (Right state)
 initializeErasureCheckpoint

initializeErasureCheckpoint
    :: Desk
    -> OriginalErasureState
    -> IO (Either OriginalErasureCodecError ())
initializeErasureCheckpoint desk state = case (deskBook desk, deskPeer desk) of
    (Id book, Id peer) ->
        writeCredential (deskStore desk) book peer checkpointLabel (BA.convert (checkpointOf state)) >>= \case
            Left _ -> pure (Left ErasureKeyUnavailable)
            Right () -> pure (Right ())


checkpointLabel :: String
checkpointLabel = "original-erasure/checkpoint"


checkpointOf :: OriginalErasureState -> ByteString
checkpointOf state =
    LBS.toStrict (Builder.toLazyByteString (Builder.word64BE count))
        <> TE.encodeUtf8 (digestHex (checkpointDigest (sealsInOrder state)))
    where
        count = fromIntegral (length (sealsInOrder state))


checkpointDigest :: [OriginalErasureSealBody] -> ByteString
 checkpointDigest seals =
     TE.encodeUtf8
         ( digestHex
             ( sha256 (LBS.toStrict (encodeCanonical (toStored (map sealId seals))))
                 :: OriginalErasureCheckpointDigest
             )
         )


decodeCount :: ByteString -> Word64
decodeCount = BS.foldl' (\count byte -> (shiftL count 8) .|. fromIntegral byte) 0


recordPeerReceipt
    :: Desk
    -> OpenLineage
    -> Chronicle
    -> PeerId
    -> ByteString
    -> IO (Either OriginalErasureCodecError Bool)
recordPeerReceipt desk lineage chronicle peer hello =
    case readGreeting hello of
        Left _ -> pure (Left ErasureAttachmentMalformed)
        Right greeting -> do
            named <- recordAttachmentsNamed lineage
            case named of
                Left _ -> pure (Left ErasureAttachmentStoreFailure)
                Right local -> do
                    let
                        active =
                            any
                                (\member -> memberPeer member == peer && memberRevokedAt member == Nothing)
                                (findAllMembers (bookMembership (chronicled chronicle)))
                        complete = Map.keysSet local == attachmentsHere greeting
                    if not active
                        then pure (Right False)
                        else
                            loadOriginalErasure desk lineage chronicle >>= \case
                                Left failure -> writeReceipt (BS.replicate 72 0) (Left failure)
                                Right loaded ->
                                    checkErasureCheckpoint desk chronicle loaded >>= \case
                                        Left ErasureCheckpointMissing ->
                                            writeReceipt (if complete then checkpointOf loaded else BS.replicate 72 0) (Right loaded)
                                        Left failure -> writeReceipt (BS.replicate 72 0) (Left failure)
                                        Right verified ->
                                            writeReceipt (if complete then checkpointOf verified else BS.replicate 72 0) (Right verified)
    where
        writeReceipt marker verified = case (peer, deskBook desk, deskPeer desk) of
            (Id remote, Id book, Id localPeer) ->
                writeCredential
                    (deskStore desk)
                    book
                    localPeer
                    (receiptLabel remote)
                    (BA.convert marker)
                     >>= \case
                         Left _ -> pure (Left ErasureKeyUnavailable)
                         Right () -> case verified of
                             Right state
                                 | marker == checkpointOf state && marker /= BS.replicate 72 0 ->
                                     allPeersHaveSeals desk chronicle state >>= \case
                                         False -> pure (Right True)
                                         True ->
                                             initializeErasureCheckpoint desk state >>= \case
                                                 Left failure -> pure (Left failure)
                                                 Right () -> pure (Right True)
                             Left failure -> pure (Left failure)
                             _ -> pure (Right False)

 allPeersHaveSeals :: Desk -> Chronicle -> OriginalErasureState -> IO Bool
 allPeersHaveSeals desk chronicle state = null <$> peersWithoutSeals desk chronicle state
allPeersHaveSeals desk chronicle state = null <$> peersWithoutSeals desk chronicle state


peersWithoutSeals :: Desk -> Chronicle -> OriginalErasureState -> IO [PeerId]
peersWithoutSeals desk chronicle state =
    filterM (fmap not . hasReceipt) peers
    where
        peers =
            [ memberPeer member
            | member <- findAllMembers (bookMembership (chronicled chronicle))
            , memberRevokedAt member == Nothing
            , memberPeer member /= deskPeer desk
            ]
        expected = checkpointOf state
        hasReceipt (Id peer) = case (deskBook desk, deskPeer desk) of
            (Id book, Id localPeer) ->
                readCredential (deskStore desk) book localPeer (receiptLabel peer) >>= \case
                     Right (Just raw) -> pure (BA.convert raw == expected)
                     _ -> pure False

 receiptLabel :: UUID.UUID -> String
 receiptLabel peer = "original-erasure/receipt/" <> T.unpack (UUID.toText peer)
receiptLabel peer = "original-erasure/receipt/" <> T.unpack (UUID.toText peer)


loadOriginalErasure
    :: Desk
    -> OpenLineage
    -> Chronicle
    -> IO (Either OriginalErasureCodecError OriginalErasureState)
loadOriginalErasure desk lineage chronicle =
    recordAttachments lineage >>= \case
        Left _ -> pure (Left ErasureAttachmentStoreFailure)
        Right attachments -> do
            let
                erasureAttachments = filter (T.isPrefixOf "owl/original-erasure/" . kind) attachments
                relevant = filter ((== erasureKind) . kind) erasureAttachments
            if length relevant /= length erasureAttachments
                then pure (Left ErasureAttachmentMalformed)
                else do
                    decoded <- traverse (decodeAttachment desk chronicle) relevant
                    pure $ do
                        payloads <- sequence decoded
                        let
                            seals = sortOn (sealSequence . erasureSealBody) [seal | ErasureSealPayload seal <- payloads]
                            locations = [location | ErasureLocationPayload location <- payloads]
                        withSeals <- foldl' applySeal (Right emptyOriginalErasure) seals
                        foldl' applyLocation withSeals locations
    where
        applySeal result seal = do
            state <- result
            either (Left . ErasureStateConflict) Right (applyOriginalErasureSeal seal state)
        applyLocation result location = do
            state <- result
            either (Left . ErasureStateConflict) Right (applyOriginalLocationErased location state)


decodeAttachment
    :: Desk
    -> Chronicle
    -> Attachment
    -> IO (Either OriginalErasureCodecError OriginalErasurePayload)
decodeAttachment desk chronicle attachment
    | kind attachment /= erasureKind = pure (Left ErasureAttachmentMalformed)
    | BS.length bytes < 16 + 24 + 16 = pure (Left ErasureAttachmentMalformed)
    | otherwise = case keyName (BS.take 16 bytes) of
        Nothing -> pure (Left ErasureAttachmentMalformed)
        Just name ->
            heldKey desk name >>= \case
                Left _ -> pure (Left ErasureKeyUnavailable)
                Right Nothing -> pure (Left ErasureKeyUnavailable)
                Right (Just raw) -> do
                    let
                        nonce = BS.take 24 (BS.drop 16 bytes)
                        ciphertext = BS.drop 40 bytes
                        key = deriveFromRecordKey raw "owl/original-erasure/1"
                    case openBytes key nonce (associatedData desk name) ciphertext of
                        Left _ -> pure (Left ErasureAttachmentMalformed)
                        Right plain -> case parseEnvelope plain of
                            Left _ -> pure (Left ErasureAttachmentMalformed)
                            Right (payload, signature) ->
                                verifyPayload desk chronicle payload signature
    where
        bytes = payload attachment


parseEnvelope :: ByteString -> Either String (OriginalErasurePayload, ByteString)
parseEnvelope bytes = do
    value <- maybe (Left "invalid envelope") Right (Aeson.decodeStrict' bytes)
    parseEither parser value
    where
        parser = Aeson.withObject "OriginalErasure" \o -> do
            exactFields "OriginalErasure" ["format", "payload", "signature"] o
            version "OriginalErasure" 1 =<< o .: "format"
             payloadValue <- o .: "payload"
             parsed <- settled (fromStored payloadValue)
             signatureHex <- o .: "signature"
             signature <-
                 either
                     (const (fail "invalid signature encoding"))
                     pure
                     (convertFromBase Base16 (TE.encodeUtf8 signatureHex))
             pure (parsed, signature)


verifyPayload
    :: Desk
    -> Chronicle
    -> OriginalErasurePayload
     -> ByteString
     -> IO (Either OriginalErasureCodecError OriginalErasurePayload)
 verifyPayload desk chronicle payload signature = do
     let
         (peer, epoch) = case payload of
             ErasureSealPayload seal ->
                 ( erasureAttestedBy (erasureSealAttestation seal)
                 , erasureAttestedEpoch (erasureSealAttestation seal)
                )
            ErasureLocationPayload erased ->
                ( locationErasedBy (erasedAttestation erased)
                , locationErasedEpoch (erasedAttestation erased)
                )
        membership = bookMembership (chronicled chronicle)
    case validAt peer epoch membership of
        Nothing -> pure (Left ErasureSignerNotMember)
        Just member ->
            case maybeCryptoError (Ed.publicKey (memberSigningKeyBytes (memberSigningKey member))) of
                Nothing -> pure (Left ErasureSignerNotMember)
                Just public ->
                    case verifyBody public erasureKind (toStored payload) signature of
                        Left _ -> pure (Left ErasureSignatureInvalid)
                        Right () -> validatePayload desk chronicle payload


validatePayload
    :: Desk
    -> Chronicle
    -> OriginalErasurePayload
     -> IO (Either OriginalErasureCodecError OriginalErasurePayload)
 validatePayload desk chronicle payload = case payload of
     ErasureSealPayload seal -> do
         let
             body = erasureSealBody seal
         if sealBook body /= deskBook desk
             then pure (Left ErasureWrongBook)
             else
                 if sealId body
                     /= sealId
                         ( sealBodyFor
                             (sealBook body)
                             (sealSequence body)
                             (sealEvidence body)
                             (sealArtifact body)
                             (sealContentHash body)
                             (sealDeclarationTx body)
                             (sealDeclarationDigest body)
                             (sealLocations body)
                         )
                     then pure (Left ErasureSealDigestMismatch)
                     else
                         if Map.lookup (sealDeclarationTx body) (txDigests chronicle) /= Just (sealDeclarationDigest body)
                             then pure (Left ErasureDeclarationMismatch)
                             else
                                 if not (declaresOriginal body chronicle)
                                     then pure (Left ErasureDeclarationMismatch)
                                     else case Evidence.findEvidence (sealEvidence body) (bookEvidence (chronicled chronicle)) of
                                         Just evidence
                                             | Evidence.artifactId (Evidence.originalArtifact evidence) /= sealArtifact body
                                                 || Evidence.artifactHash (Evidence.originalArtifact evidence) /= sealContentHash body ->
                                                 pure (Left ErasureDeclarationMismatch)
                                         _ -> pure (Right payload)
     ErasureLocationPayload _ -> pure (Right payload)


declaresOriginal :: OriginalErasureSealBody -> Chronicle -> Bool
declaresOriginal body chronicle =
    any matches (transcript chronicle)
    where
        matches (header, events) =
            txId header == sealDeclarationTx body
                && any matchesEvent events
        matchesEvent (RedactionEvent (OriginalRedacted evidence artifact _ _ locations)) =
            evidence == sealEvidence body
                && artifact == sealArtifact body
                && Set.fromList locations == sealLocations body
                && Set.size (Set.fromList locations) == length locations
        matchesEvent _ = False


verifySigner
    :: Chronicle
    -> PeerId
    -> Epoch
    -> Value
     -> ByteString
     -> Either OriginalErasureCodecError ()
 verifySigner chronicle peer epoch value signature = do
     member <-
         maybe
             (Left ErasureSignerNotMember)
             Right
             (validAt peer epoch (bookMembership (chronicled chronicle)))
     public <-
         maybe
             (Left ErasureSignerNotMember)
             Right
             (maybeCryptoError (Ed.publicKey (memberSigningKeyBytes (memberSigningKey member))))
     either
         (const (Left ErasureSignatureInvalid))
         Right
         (verifyBody public erasureKind value signature)


signingSecret :: Desk -> IO (Either OriginalErasureCodecError Ed.SecretKey)
signingSecret desk = case deskBook desk of
    Id book -> case deskPeer desk of
        Id peer ->
            readKey (deskStore desk) book peer SigningKey >>= \case
                 Left _ -> pure (Left ErasureSigningKeyUnavailable)
                 Right Nothing -> pure (Left ErasureSigningKeyUnavailable)
                 Right (Just raw) ->
                     pure
                         (maybe (Left ErasureSigningKeyUnavailable) Right (maybeCryptoError (Ed.secretKey (BA.convert raw))))
 associatedData :: Desk -> KeyName -> ByteString
 associatedData desk name =
     let
         Id book = deskBook desk
     in
         BS.concat ["owl/original-erasure/1", LBS.toStrict (UUID.toByteString book), keyNameBytes name]
    let Id book = deskBook desk
    in BS.concat ["owl/original-erasure/1", LBS.toStrict (UUID.toByteString book), keyNameBytes name]
