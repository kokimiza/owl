-- | エンジンへの指示。
module Infrastructure.Ipc.Message.ToEngine
    ( Discovery (..)
    , ToEngine (..)
    , encodeToEngine
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Text.Encoding qualified as TE

import Infrastructure.Ipc.Message.Address
import Infrastructure.Ipc.Message.Wire
import Infrastructure.Ipc.Wire


-- | mDNS による発見のしかた。値は不透明な組織の値（32 バイト）。
data Discovery
    = NoDiscovery
    | -- | 相手を見つけ、自分も広告する
      Advertised ByteString
    | -- | 相手を見つけるだけで、自分を広告しない。すぐに止まる起動に使う
      BrowseOnly ByteString
    deriving stock (Eq, Show)


-- | owl → hushway。
data ToEngine
    = -- | 自端末・待ち受けるアドレス・発見のしかた
      Start UUID Address Discovery
    | Connect Address
    | AuthProof Word64 ByteString
    | AuthDecline Word64
    | PeerVerdict Word64 Bool
    | Announce Word64 ByteString
    | PairPayload Word64 ByteString
    | -- | Anti-Entropy の在庫（要求番号・16 バイトずつ並べたオブジェクト ID）
      Inventory Word64 ByteString
    | -- | 転送する暗号化オブジェクト（要求番号・オブジェクト ID・バイト列・優先クラスか）
      ObjectData Word64 UUID ByteString Bool
    | ObjectMissing Word64 UUID
    | -- | 自端末の Manifest（要求番号・seq・バイト列）
      ManifestData Word64 Word64 ByteString
    | -- | 原本の区切り（要求番号・位置・全体・包装した転送鍵・nonce・暗号文・区切りのハッシュ）
      EvidenceData Word64 Word64 Word64 ByteString ByteString ByteString ByteString
    | EvidenceRefused Word64 Word64
    | -- | 原本の取得（相手の端末・証憑 ID・再開位置）
      FetchEvidence UUID UUID Word64
    | -- | 今すぐ照合する（接続番号、0 はすべて）
      SyncNow Word64
    | -- | Discovery Lease の告知（owl が署名した不透明なバイト列、1〜1024 バイト。6.21.5）
      LeaseAnnounce ByteString
    | -- | 保存先のファイル探索（要求番号・根・件数上限・深さ上限・全体ハッシュの大きさ上限・全体ハッシュを読むか。6.21.5）
      ScanStorage Word64 Text Word64 Word64 Word64 Bool
    | -- | 記録の挨拶を相手へ送る（接続・中身は解釈しない）
      SendGreeting Word64 ByteString
    | -- | 記録の伝文を相手へ送る（接続・中身は解釈しない）
      SendParcel Word64 ByteString
    | -- | 相手との接続を切る
      Disconnect Word64
    | -- | その端末との接続をすべて切る
      DisconnectPeer UUID
    deriving stock (Eq, Show)


encodeToEngine :: ToEngine -> ByteString
encodeToEngine =
    run . \case
        Start peer listen discovery ->
            message
                1
                ( bytes 1 (uuidBytes peer)
                    <> message 2 (address listen)
                    <> case discovery of
                        NoDiscovery -> mempty
                        Advertised value -> bytes 3 value
                        BrowseOnly value -> bytes 3 value <> varint 4 1
                )
        Connect to -> message 2 (message 1 (address to))
        AuthProof conn proof -> message 3 (varint 1 conn <> bytes 2 proof)
        AuthDecline conn -> message 4 (varint 1 conn)
        PeerVerdict conn accepted -> message 5 (varint 1 conn <> varint 2 (if accepted then 1 else 0))
        Announce n hash -> message 6 (varint 1 n <> bytes 2 hash)
        PairPayload conn payload -> message 7 (varint 1 conn <> bytes 2 payload)
        Inventory request ids -> message 8 (varint 1 request <> bytes 2 ids)
        ObjectData request objectId body priority ->
            message
                9
                ( varint 1 request
                    <> bytes 2 (uuidBytes objectId)
                    <> bytes 3 body
                    <> varint 4 (if priority then 1 else 0)
                )
        ObjectMissing request objectId ->
            message 10 (varint 1 request <> bytes 2 (uuidBytes objectId))
        ManifestData request manifestSeq body ->
            message 11 (varint 1 request <> varint 2 manifestSeq <> bytes 3 body)
        EvidenceData request offset total wrapped nonce ciphertext hash ->
            message
                12
                ( varint 1 request
                    <> varint 2 offset
                    <> varint 3 total
                    <> bytes 4 wrapped
                    <> bytes 5 nonce
                    <> bytes 6 ciphertext
                    <> bytes 7 hash
                )
        EvidenceRefused request reason -> message 13 (varint 1 request <> varint 2 reason)
        FetchEvidence peer evidence offset ->
            message 14 (bytes 1 (uuidBytes peer) <> bytes 2 (uuidBytes evidence) <> varint 3 offset)
        SyncNow conn -> message 15 (varint 1 conn)
        LeaseAnnounce announcement -> message 16 (bytes 1 announcement)
        SendGreeting conn body -> message 18 (varint 1 conn <> bytes 2 body)
        SendParcel conn body -> message 19 (varint 1 conn <> bytes 2 body)
        Disconnect conn -> message 20 (varint 1 conn)
        DisconnectPeer peer -> message 21 (bytes 1 (uuidBytes peer))
        ScanStorage request root entries depth fileBytes full ->
            message
                17
                ( varint 1 request
                    <> bytes 2 (TE.encodeUtf8 root)
                    <> varint 3 entries
                    <> varint 4 depth
                    <> varint 5 fileBytes
                    <> varint 6 (if full then 1 else 0)
                )
    where
        address (Address ip port) = bytes 1 ip <> varint 2 (fromIntegral port)
