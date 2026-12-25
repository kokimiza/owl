-- | 参加した端末に渡す、期限と署名を持つ構成員の一覧（9.10.3）。
module Infrastructure.Membership.Joined
    ( JoinedMembership (..)
    , joinedBody
    , signJoinedMembership
    , joinedKind
    , encodeJoinedMembership
    , decodeJoinedMembership
    , verifyJoinedMembership
    , joinedMembershipFile
    , saveJoinedMembership
    , loadJoinedMembership
    , discardJoinedMembership
    , provisionalMembership
    , decodePairResponse
    , encodePairResponse
    , storedField
    , memberValue
    , decodeMember
    )
where

import Control.Exception (IOException, try)
import Control.Monad (unless, (>=>))
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.UUID.Types (UUID)
import System.Directory (removeFile)
import System.FilePath ((</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Crypto (signBody, verifyBody)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.Store.KeyEnvelope
import Infrastructure.Store.Layout (readStrict, stateDir, writeDurably)


{- | 参加した端末に渡す構成員の一覧（9.10.3）。招待した端末が署名し、期限を持つ。
参加した端末は、帳簿の複製が自分の登録に追いつくまでの間だけ、これを同期の認証の根拠にする。
-}
data JoinedMembership = JoinedMembership {
    joinedOrganization :: OrganizationId
    , joinedBook :: BookId
    , joinedInviter :: UUID
    -- ^ 署名した（招待した）端末
    , joinedInviterEpoch :: Epoch
    -- ^ 署名した端末の登録の Epoch（固定した署名公開鍵の置き場の名前に入る）
    , joinedValidUntil :: UTCTime
    -- ^ この時刻以降は使わない（秒の単位）
    , joinedMembers :: [Member]
    , joinedSignature :: ByteString
    }
    deriving stock Show


-- | 署名の対象（署名を除く全部）。
joinedBody :: JoinedMembership -> Value
joinedBody j =
    object
        [ "format" .= (1 :: Int)
        , "organization" .= toStored (joinedOrganization j)
        , "book" .= toStored (joinedBook j)
        , "inviter" .= toStored (Id (joinedInviter j) :: PeerId)
        , "inviterEpoch" .= toStored (joinedInviterEpoch j)
        , "validUntil" .= (floor (utcTimeToPOSIXSeconds (joinedValidUntil j)) :: Integer)
        , "members" .= map memberValue (joinedMembers j)
        ]


-- | 招待した端末の署名鍵（@seed@）で一覧に署名する。期限は秒の単位に切り捨てる。
signJoinedMembership
    :: ScrubbedBytes
    -> OrganizationId
    -> BookId
    -> UUID
    -> Epoch
    -> UTCTime
    -> [Member]
    -> Maybe JoinedMembership
signJoinedMembership seed org book inviter epoch expiry members = do
    secret <- case Ed.secretKey (BA.convert seed :: ByteString) of
        CryptoPassed key -> Just key
        CryptoFailed _ -> Nothing
    let
        unsigned =
            JoinedMembership
                org
                book
                inviter
                epoch
                (posixSecondsToUTCTime (fromInteger (floor (utcTimeToPOSIXSeconds expiry))))
                members
                BS.empty
    signature <- either (const Nothing) Just (signBody secret joinedKind (joinedBody unsigned))
    pure unsigned {joinedSignature = signature}


joinedKind :: Text
joinedKind = "JoinedMembership"


encodeJoinedMembership :: JoinedMembership -> Value
encodeJoinedMembership j =
    object
        ["body" .= joinedBody j, "signature" .= TE.decodeUtf8 (convertToBase Base16 (joinedSignature j))]


-- | 形だけを読む（署名は 'loadJoinedMembership' と参加の手続きが確かめる）。
decodeJoinedMembership :: Value -> Aeson.Parser JoinedMembership
decodeJoinedMembership = Aeson.withObject "JoinedMembership" \o -> do
    body <- o .: "body"
    signatureHex <- o .: "signature"
    signature <- either fail pure (convertFromBase Base16 (TE.encodeUtf8 signatureHex))
    Aeson.withObject
        "body"
        ( \b -> do
            format <- b .: "format"
            unless (format == (1 :: Int)) (fail "JoinedMembership の版が違う")
            org <- storedField b "organization"
            book <- storedField b "book"
            Id inviter <- storedField @PeerId b "inviter"
            epoch <- storedField b "inviterEpoch"
            expiry <- b .: "validUntil"
            members <- b .: "members" >>= traverse decodeMember
            pure
                ( JoinedMembership
                    org
                    book
                    inviter
                    epoch
                    (posixSecondsToUTCTime (fromInteger expiry))
                    members
                    signature
                )
        )
        body


-- | 一覧の署名が、署名公開鍵 @public@ のものか。
verifyJoinedMembership :: ByteString -> JoinedMembership -> Bool
verifyJoinedMembership public j = case Ed.publicKey public of
    CryptoPassed key -> either (const False) (const True) (verifyBody key joinedKind (joinedBody j) (joinedSignature j))
    CryptoFailed _ -> False


-- | 参加のときに受け取った構成員の一覧。端末ごとのファイルで、同期しない。
joinedMembershipFile :: FilePath -> FilePath
joinedMembershipFile root = stateDir root </> "joined-membership.json"


-- | 検証を終えた一覧を、複製が追いつくまでの認証のために残す。
saveJoinedMembership :: FilePath -> JoinedMembership -> IO ()
saveJoinedMembership root j =
    writeDurably root True (joinedMembershipFile root) (canonicalJson (encodeJoinedMembership j))


{- | 残した一覧から、この帳簿の組織と Membership を作る（9.10.3）。
端末ローカルのファイルは改変されうるので、ペアリングで固定した招待した端末の署名公開鍵で署名を確かめる。
なければ・読めなければ・署名が合わなければ・期限を過ぎていれば・別の帳簿なら 'Nothing'。
-}
loadJoinedMembership
    :: KeyStore -> FilePath -> UUID -> UTCTime -> BookId -> IO (Maybe (OrganizationId, MembershipState))
loadJoinedMembership keys root peer now book@(Id repository) = do
    raw <- try @IOException (readStrict (joinedMembershipFile root))
    case either (const Nothing) (Aeson.decodeStrict >=> Aeson.parseMaybe decodeJoinedMembership) raw of
        Just j
            | joinedBook j == book
            , now < joinedValidUntil j -> do
                let
                    Epoch granted = joinedInviterEpoch j
                pinned <- readKey keys repository peer (TrustedSigner (joinedInviter j) (fromIntegral granted))
                pure case pinned of
                    Right (Just public)
                        | verifyJoinedMembership (BA.convert public) j ->
                            (joinedOrganization j,) <$> provisionalMembership (joinedOrganization j) (joinedMembers j)
                    _ -> Nothing
        _ -> pure Nothing


-- | 帳簿に自分の登録が現れたら、一覧は要らない（以後は帳簿だけに拠る。9.10.3）。
discardJoinedMembership :: FilePath -> IO ()
discardJoinedMembership root = () <$ try @IOException (removeFile (joinedMembershipFile root))


{- | 構成員の一覧だけから作る Membership（9.10.3）。Root 鍵の署名は確かめられないので、
包装した端末の権限と署名・参加した端末の登録の確認にだけ使う。
-}
provisionalMembership :: OrganizationId -> [Member] -> Maybe MembershipState
provisionalMembership org members =
    (\root -> membershipFromSegments org root latest 1 members)
        <$> mkOrganizationRootKey (BS.replicate 32 0)
    where
        latest = foldl' max (Epoch 1) (map memberGrantedAt members)


-- | 参加の応答：署名付きの構成員の一覧と、参加した端末宛てに包装した鍵。
decodePairResponse :: ByteString -> Maybe (JoinedMembership, [KeyEnvelope])
decodePairResponse bytes = do
    value <- Aeson.decodeStrict bytes
    Aeson.parseMaybe
        ( Aeson.withObject "PairResponse" \o -> do
            format <- o .: "format"
            kind <- o .: "kind"
            unless (format == (1 :: Int) && kind == ("PairResponse" :: Text)) (fail "PairResponse でない")
            joined <- o .: "membership" >>= decodeJoinedMembership
            envelopeValues <- o .: "envelopes"
            envelopes <- traverse (either fail pure . decodeKeyEnvelope) envelopeValues
            pure (joined, envelopes)
        )
        value


encodePairResponse :: JoinedMembership -> [KeyEnvelope] -> ByteString
encodePairResponse joined envelopes =
    LBS.toStrict
        ( canonicalJson
            ( object
                [ "format" .= (1 :: Int)
                , "kind" .= ("PairResponse" :: Text)
                , "membership" .= encodeJoinedMembership joined
                , "envelopes" .= map encodeKeyEnvelope envelopes
                ]
            )
        )


storedField :: Stored a => Aeson.Object -> Aeson.Key -> Aeson.Parser a
storedField o k = o .: k >>= either fail pure . parseStored


memberValue :: Member -> Value
memberValue member =
    object
        [ "peer" .= toStored (memberPeer member)
        , "signing" .= toStored (memberSigningKey member)
        , "exchange" .= toStored (memberExchangeKey member)
        , "role" .= toStored (memberRole member)
        , "grantedAt" .= toStored (memberGrantedAt member)
        , "revokedAt" .= maybe Null (toStored . fst) (memberRevokedAt member)
        ]


decodeMember :: Value -> Aeson.Parser Member
decodeMember = Aeson.withObject "member" \o -> do
    peer <- storedField o "peer"
    signing <- storedField o "signing"
    exchange <- storedField o "exchange"
    role <- storedField o "role"
    granted <- storedField o "grantedAt"
    revoked <-
        o .: "revokedAt" >>= \case
            Null -> pure Nothing
            v -> Just <$> either fail pure (parseStored v)
    pure (mkMemberSegment peer signing exchange role granted revoked)
