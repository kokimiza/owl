{- | 統合の検証の記録（設計書 9.3.3）：端末が統合 Tx の内容を親から計算し直して確かめたことを、署名付きで残す。
統合 Tx 自体は署名を持たないので、どの端末がいつ、どの内容を確かめたかはこの記録だけが示す。

確かめた内容は 'TxDigest' で指す。Tx の ID だけでは、同じ ID の別の内容を確かめたことと区別できない。
-}
module Infrastructure.Store.MergeAttestation
    ( MergeAttestation (..)
    , encodeMergeAttestation
    , decodeMergeAttestation
    )
where

import Control.Monad (unless)
import Data.Aeson (Value, object, (.:), (.=))
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Data.Aeson.Types qualified as Aeson

import Domain.Book (BookId)
import Domain.Book.Merge.Identity (mergeRule)
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec (Stored (..), exactRecord, unsupported, version)


data MergeAttestation = MergeAttestation {
    attestedBook :: BookId
    , attestingPeer :: UUID
    , attestingEpoch :: Epoch
    , attestedMerge :: Id 'KTx
    , attestedDigest :: TxDigest
    , attestedAt :: UTCTime
    }
    deriving stock (Eq, Show)


mergeAttestationFormat :: Int
mergeAttestationFormat = 1


encodeMergeAttestation :: MergeAttestation -> Value
encodeMergeAttestation a =
    object
        [ "format" .= mergeAttestationFormat
        , "repository" .= toStored (attestedBook a)
        , "peer" .= toStored (attestingPeer a)
        , "epoch" .= toStored (attestingEpoch a)
        , "merge" .= object ["tx" .= toStored (attestedMerge a), "digest" .= toStored (attestedDigest a)]
        , "rule" .= mergeRule
        , "at" .= toStored (attestedAt a)
        ]


decodeMergeAttestation :: Value -> Either String MergeAttestation
decodeMergeAttestation = Aeson.parseEither
    $ exactRecord
        "Attestation"
        ["format", "repository", "peer", "epoch", "merge", "rule", "at"]
    $ \o -> do
        version "Attestation の形式" mergeAttestationFormat =<< o .: "format"
        rule <- o .: "rule"
        unless (rule == mergeRule) (unsupported "未知の統合規則")
        let
            field :: Stored a => Aeson.Key -> Aeson.Parser a
            field k = o .: k >>= fromStored
        (merge, digest) <- o .: "merge" >>= mergeOf
        MergeAttestation
            <$> field "repository"
            <*> field "peer"
            <*> field "epoch"
            <*> pure merge
            <*> pure digest
            <*> field "at"
    where
        mergeOf = exactRecord "merge" ["tx", "digest"] \o ->
            (,) <$> (o .: "tx" >>= fromStored) <*> (o .: "digest" >>= fromStored)
