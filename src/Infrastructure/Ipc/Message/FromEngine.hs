-- | エンジンからの出来事。
module Infrastructure.Ipc.Message.FromEngine
    ( ScanCandidate (..)
    , ScanFailure (..)
    , FromEngine (..)
    , decodeFromEngine
    , telemetry
    , role
    , startFailure
    , rejectKind
    , ioFailure
    )
where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word64)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Steady.Utf8 qualified as Utf8

import Infrastructure.Ipc.Message.Address
import Infrastructure.Ipc.Message.Wire
import Infrastructure.Ipc.Wire
import Query.NetworkPulse
    ( ConnNo (..)
    , ConnRole (..)
    , IoFailure (..)
    , ListenFailure (..)
    , RejectKind (..)
    , Telemetry (..)
    )


-- | 探索で見つけた候補。場所は根からの相対パスで、識別子ではない。
data ScanCandidate = ScanCandidate {
    scanLocator :: Text
    , scanSize :: Word64
    , scanPartialHash :: ByteString
    -- ^ 部分ハッシュ（32 バイト。同一性の確定には使わない）
    , scanFullHash :: Maybe ByteString
    -- ^ 全体の SHA-256（読んでいなければ 'Nothing'）
    }
    deriving stock (Eq, Show)


-- | 探索そのものの失敗。空の結果とは区別する。
data ScanFailure
    = ScanRootMissing
    | ScanRootNotDirectory
    | ScanRootUnreadable
    | ScanInvalidLimits
    deriving stock (Eq, Show)


-- | hushway → owl。
data FromEngine
    = Hello Word32 ByteString
    | StartFailed ListenFailure
    | AuthChallenge Word64 Exporter ConnRole UUID
    | PeerProof Word64 ByteString
    | PeerAuthenticated Word64 UUID
    | ConnectionClosed Word64
    | ManifestAnnounced Word64 UUID Word64 ByteString
    | EngineTelemetry Telemetry
    | PairReceived Word64 ByteString
    | -- | 在庫がほしい（要求番号・照合を始めた端末。自端末の更新なら 'Nothing'）
      InventoryRequest Word64 (Maybe UUID)
    | -- | オブジェクトがほしい（要求番号・オブジェクト ID・求めた端末）
      ObjectRequest Word64 UUID UUID
    | ManifestRequest Word64 UUID
    | -- | 受け取った暗号化オブジェクト（接続・送った端末・オブジェクト ID・ObjectHash・バイト列）
      ReceivedObject Word64 UUID UUID ByteString ByteString
    | ReceivedManifest Word64 UUID ByteString
    | -- | 原本の要求（要求番号・接続・要求した端末・証憑 ID・位置）
      EvidenceRequest Word64 Word64 UUID UUID Word64
    | -- | 原本の区切り（接続・送った端末・証憑 ID・位置・全体・包装した転送鍵・nonce・暗号文・ハッシュ）
      EvidenceChunk Word64 UUID UUID Word64 Word64 ByteString ByteString ByteString ByteString
    | EvidenceFailed UUID UUID Word64
    | -- | Discovery Lease の告知が届いた（接続・送った端末・不透明な告知。検証は owl）
      LeaseAnnounced Word64 UUID ByteString
    | -- | 探索の結果（要求番号・候補・飛ばした数・打ち切り・失敗・最後か）
      ScanResult Word64 [ScanCandidate] Word64 Bool (Maybe ScanFailure) Bool
    | -- | 記録の挨拶が届いた（接続・送ってきた端末・中身）
      GreetingReceived Word64 UUID ByteString
    | -- | 記録の伝文が届いた（接続・送ってきた端末・中身）
      ParcelReceived Word64 UUID ByteString
    deriving stock (Eq, Show)


-- | 読めない・定義に合わないメッセージは 'Nothing'。
decodeFromEngine :: ByteString -> Maybe FromEngine
decodeFromEngine input = do
    (n, body) <- decodeFields input >>= lastOf [1 .. 21]
    fields <- case body of
        Bytes b -> decodeFields b
        _ -> Nothing
    let
        u64 i = varintAt i fields
        blob i = bytesAt i fields
        sized len i = blob i >>= \b -> b <$ guard (BS.length b == len)
        peer i = blob i >>= uuidOf
        proof = blob 2 >>= \b -> b <$ guard (BS.length b <= proofLimit)
        pair = blob 2 >>= \b -> b <$ guard (BS.length b <= pairPayloadLimit)
        hash i = blob i >>= \b -> b <$ guard (BS.length b >= 1 && BS.length b <= 64)
        lease i = blob i >>= \b -> b <$ guard (BS.length b >= 1 && BS.length b <= 1024)
        maybePeer i = case blob i of
            Nothing -> Just Nothing
            Just b
                | BS.null b -> Just Nothing
                | otherwise -> Just <$> uuidOf b
    case n of
        1 -> Hello <$> (u64 1 >>= narrow) <*> sized tokenLength 2
        2 -> StartFailed <$> (u64 1 >>= startFailure)
        3 -> AuthChallenge <$> u64 1 <*> (Exporter <$> sized 32 2) <*> (u64 3 >>= role) <*> peer 4
        4 -> PeerProof <$> u64 1 <*> proof
        5 -> PeerAuthenticated <$> u64 1 <*> peer 2
        6 -> ConnectionClosed <$> u64 1
        7 -> ManifestAnnounced <$> u64 1 <*> peer 2 <*> u64 3 <*> hash 4
        8 -> EngineTelemetry <$> telemetry fields
        9 -> PairReceived <$> u64 1 <*> pair
        10 -> InventoryRequest <$> u64 1 <*> maybePeer 2
        11 -> ObjectRequest <$> u64 1 <*> peer 2 <*> peer 3
        12 -> ManifestRequest <$> u64 1 <*> peer 2
        13 -> ReceivedObject <$> u64 1 <*> peer 2 <*> peer 3 <*> hash 4 <*> blob 5
        14 -> ReceivedManifest <$> u64 1 <*> peer 2 <*> blob 3
        15 -> EvidenceRequest <$> u64 1 <*> u64 2 <*> peer 3 <*> peer 4 <*> u64 5
        16 ->
            EvidenceChunk
                <$> u64 1
                <*> peer 2
                <*> peer 3
                <*> u64 4
                <*> u64 5
                <*> blob 6
                <*> blob 7
                <*> blob 8
                <*> hash 9
        17 -> EvidenceFailed <$> peer 1 <*> peer 2 <*> u64 3
        18 -> LeaseAnnounced <$> u64 1 <*> peer 2 <*> lease 3
        19 ->
            ScanResult
                <$> u64 1
                <*> scanCandidates fields
                <*> u64 3
                <*> boolean fields 4
                <*> (u64 5 >>= scanFailure)
                <*> boolean fields 6
        20 -> GreetingReceived <$> u64 1 <*> peer 2 <*> blob 3
        21 -> ParcelReceived <$> u64 1 <*> peer 2 <*> blob 3
        _ -> Nothing
    where
        boolean fs i =
            varintAt i fs >>= \case
                0 -> Just False
                1 -> Just True
                _ -> Nothing
        scanFailure = \case
            0 -> Just Nothing
            1 -> Just (Just ScanRootMissing)
            2 -> Just (Just ScanRootNotDirectory)
            3 -> Just (Just ScanRootUnreadable)
            4 -> Just (Just ScanInvalidLimits)
            _ -> Nothing
        scanCandidates fs = do
            let
                bodies = [b | (2, Bytes b) <- fs]
            guard (length bodies <= 4096)
            guard (all (\(n', v) -> n' /= 2 || isBytes v) fs)
            traverse scanCandidate bodies
        isBytes (Bytes _) = True
        isBytes _ = False
        scanCandidate body = do
            inner <- decodeFields body
            locatorBytes <- bytesAt 1 inner
            locator <- either (const Nothing) Just (Utf8.decodeUtf8' locatorBytes)
            guard (validLocator locator)
            size <- varintAt 2 inner
            partial <- bytesAt 3 inner >>= \b -> b <$ guard (BS.length b == 32)
            full <-
                bytesAt 4 inner >>= \b -> case BS.length b of
                    0 -> Just Nothing
                    32 -> Just (Just b)
                    _ -> Nothing
            pure (ScanCandidate locator size partial full)
        -- hushway からの場所も信頼しない：絶対パス・親への参照・区切りの混入を拒否する。
        validLocator locator =
            not (T.null locator)
                && T.length locator <= 4096
                && not (T.isPrefixOf "/" locator)
                && not (T.isInfixOf "\\" locator)
                && not (T.isInfixOf "\0" locator)
                && all (\part -> part /= ".." && part /= "." && not (T.null part)) (T.splitOn "/" locator)


telemetry :: Fields -> Maybe Telemetry
telemetry fields = do
    kind <- varintAt 1 fields
    case kind of
        1 -> Listening <$> address
        2 -> Dialing <$> conn <*> address
        3 -> Incoming <$> conn <*> address
        4 -> DialFailed <$> address
        5 -> TooManyConnections <$> address
        6 -> Established <$> conn <*> (varintAt 4 fields >>= role)
        7 -> Authenticated <$> conn <*> peer
        8 -> AuthRejected <$> conn <*> (varintAt 6 fields >>= rejectKind)
        9 -> StreamRefused <$> conn <*> varintAt 7 fields
        10 -> Closed <$> conn
        11 -> Announced <$> varintAt 8 fields <*> (varintAt 9 fields >>= narrow)
        12 -> GossipHeard <$> conn <*> peer <*> varintAt 8 fields
        13 -> GossipRefused <$> conn
        14 -> StreamBlocked <$> conn <*> varintAt 7 fields
        15 -> SendFailed <$> (varintAt 10 fields >>= ioFailure)
        16 -> ReceiveFailed <$> (varintAt 10 fields >>= ioFailure)
        _ -> Nothing
    where
        conn = ConnNo <$> varintAt 2 fields
        peer = bytesAt 5 fields >>= uuidOf
        address = do
            body <- messageAt 3 fields >>= id
            inner <- decodeFields body
            ip <- bytesAt 1 inner
            port <- varintAt 2 inner >>= narrow
            renderAddress <$> mkAddress ip port


role :: Word64 -> Maybe ConnRole
role = \case
    1 -> Just Dialer
    2 -> Just Listener
    _ -> Nothing


startFailure :: Word64 -> Maybe ListenFailure
startFailure = \case
    1 -> Just AddressInUse
    2 -> Just AddressNotAvailable
    3 -> Just PermissionDenied
    4 -> Just TlsFailure
    5 -> Just OtherListenFailure
    _ -> Nothing


rejectKind :: Word64 -> Maybe RejectKind
rejectKind = \case
    1 -> Just ProtocolViolation
    2 -> Just LocalOutOfOrder
    3 -> Just LocalRefused
    4 -> Just PeerRefused
    5 -> Just LocalDeclined
    _ -> Nothing


ioFailure :: Word64 -> Maybe IoFailure
ioFailure = \case
    1 -> Just NetworkDown
    2 -> Just NetworkUnreachable
    3 -> Just HostUnreachable
    4 -> Just ConnectionReset
    5 -> Just OtherIoFailure
    _ -> Nothing
