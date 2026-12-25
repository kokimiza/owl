-- | Manifest の値と符号化（設計書 9.4.1）。
module Infrastructure.Store.Manifest.Codec
    ( Manifest (..)
    , manifestFormat
    , epochValue
    , encodeManifest
    , decodeManifest
    )
where

import Data.Aeson (Value, object, (.:), (.=))
import Data.Map.Strict (Map)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Map.Strict qualified as Map

import Domain.Book (BookId)
import Domain.Shared.Digest (ManifestHash, TxDigest)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), exactFields, exactRecord, parseStored, version)


data Manifest = Manifest {
    manifestPeer :: UUID
    , manifestEpoch :: Epoch
    , manifestSeq :: Word64
    , manifestPrevious :: Maybe ManifestHash
    , manifestTips :: Map (Id 'KTx) TxDigest
    , manifestTxCount :: Int
    -- ^ 末端から到達できる Tx の数（読込時の照合に使う）
    , manifestCreatedAt :: UTCTime
    -- ^ 端末の時計による。順序の根拠にしない
    }
    deriving stock (Eq, Show)


manifestFormat :: Int
manifestFormat = 1


epochValue :: Epoch -> Integer
epochValue (Epoch n) = toInteger n


-- | 正規化する body。帳簿の ID も含める（別の帳簿の Manifest と取り違えない）。
encodeManifest :: BookId -> Manifest -> Value
encodeManifest book m =
    object
        [ "format" .= manifestFormat
        , "repository" .= toStored book
        , "peer" .= toStored (manifestPeer m)
        , "epoch" .= epochValue (manifestEpoch m)
        , "seq" .= manifestSeq m
        , "previous" .= maybe Aeson.Null toStored (manifestPrevious m)
        , "tips"
            .= [object ["tx" .= toStored t, "digest" .= toStored d] | (t, d) <- Map.toAscList (manifestTips m)]
        , "txCount" .= manifestTxCount m
        , "createdAt" .= toStored (manifestCreatedAt m)
        ]


decodeManifest :: BookId -> Value -> Either String Manifest
decodeManifest book = Aeson.parseEither $ Aeson.withObject "Manifest" \o -> do
    version "Manifest の形式" manifestFormat =<< o .: "format"
    exactFields
        "Manifest"
        ["format", "repository", "peer", "epoch", "seq", "previous", "tips", "txCount", "createdAt"]
        o
    owner <- field o "repository"
    if owner /= book
        then fail "他の帳簿の Manifest"
        else
            Manifest
                <$> field o "peer"
                <*> (o .: "epoch" >>= epochOf)
                <*> o .: "seq"
                <*> (o .: "previous" >>= \case Aeson.Null -> pure Nothing; v -> Just <$> stored v)
                <*> (Map.fromList <$> (o .: "tips" >>= traverse tipOf))
                <*> o .: "txCount"
                <*> field o "createdAt"
    where
        epochOf n
            | n >= 1 = pure (Epoch n)
            | otherwise = fail "Membership Epoch が不正"
        stored :: Stored a => Value -> Aeson.Parser a
        stored = either fail pure . parseStored
        field o k = o .: k >>= stored
        tipOf = exactRecord "tip" ["tx", "digest"] \o -> (,) <$> field o "tx" <*> field o "digest"
