{- | 用途ごとのハッシュ（設計書 9.2.4、DR-052）。

用途は型の引数で区別し、用途の違うハッシュは型が違うので比べられない。値はアルゴリズム ID を持ち、
等しいのはアルゴリズム ID と値の両方が同じときだけである（E8：異なるアルゴリズムのハッシュを一致と判定しない）。
読める ID は用途ごとに @sha256/<用途>/1@ だけで、それ以外は 'parseDigest' が拒否する（CR5）。
アルゴリズムを足すときは、ここに ID を足し、照合の結果に「比べられない」を足す。
-}
module Domain.Shared.Digest
    ( HashPurpose (..)
    , KnownPurpose (..)
    , Digest
    , digestAlgorithm
    , digestHex
    , sha256
    , sha256Text
    , parseDigest
    , parseSha256
    , frameFields
    , ContentHash
    , ObservationFingerprint
    , TxDigest
    , ManifestHash
    , ObjectHash
    , OriginalErasureSealDigest
    , OriginalErasureCheckpointDigest
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data, Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Steady.Hash qualified as Hash


data HashPurpose
    = -- | 証憑の原本のバイト列
      EvidencePurpose
    | -- | 取込の行の指紋（FR-IMP-005）
      ObservationPurpose
    | -- | 確定した報告版の数値（寄与明細を除く。6.12.5）
      ReportFiguresPurpose
    | -- | 確定した報告版の寄与明細（6.12.5）
      ReportContributionsPurpose
    | -- | Tx・統合 Tx の正規化した body（親の参照・Manifest の末端）
      TxPurpose
    | -- | Manifest の正規化した body（Manifest の連鎖）
      ManifestPurpose
    | -- | Envelope のバイト列全体（鍵なしの照合：転送・バックアップ）
      ObjectPurpose
    | -- | 利用者による Tx の承認のチャレンジ（6.25.2）
      ApprovalPurpose
    | -- | サインインのチャレンジ（6.25.3）
      SessionPurpose
    | -- | 足すパスキーの所有の証明のチャレンジ（6.25.2）
      CredentialProofPurpose
    | -- | 端末のペアリングの招待の秘密（6.22.4）
      PeerInvitationPurpose
    | -- | 抹消できる値（ソルトと値。設計書 9.15.3）
      RedactionPurpose
    | -- | 原本抹消証明の論理本文（設計書 9.15.6）
      OriginalErasureSealPurpose
    | -- | 原本抹消証明集合の高水位（設計書 9.15.6）
      OriginalErasureCheckpointPurpose


class KnownPurpose (p :: HashPurpose) where
    purposeLabel :: Proxy p -> Text


instance KnownPurpose 'EvidencePurpose where purposeLabel _ = "evidence"


instance KnownPurpose 'ObservationPurpose where purposeLabel _ = "observation"


instance KnownPurpose 'ReportFiguresPurpose where purposeLabel _ = "report-figures"


instance KnownPurpose 'ReportContributionsPurpose where purposeLabel _ = "report-contributions"


instance KnownPurpose 'TxPurpose where purposeLabel _ = "tx"


instance KnownPurpose 'ManifestPurpose where purposeLabel _ = "manifest"


instance KnownPurpose 'ObjectPurpose where purposeLabel _ = "object"


instance KnownPurpose 'ApprovalPurpose where purposeLabel _ = "actor-approval"


instance KnownPurpose 'SessionPurpose where purposeLabel _ = "actor-session"


instance KnownPurpose 'CredentialProofPurpose where purposeLabel _ = "credential-proof"


instance KnownPurpose 'PeerInvitationPurpose where purposeLabel _ = "peer-invitation"


instance KnownPurpose 'RedactionPurpose where purposeLabel _ = "redaction"


instance KnownPurpose 'OriginalErasureSealPurpose where purposeLabel _ = "original-erasure-seal"


instance KnownPurpose 'OriginalErasureCheckpointPurpose where
    purposeLabel _ = "original-erasure-checkpoint"


-- | ハッシュのアルゴリズム。用途と版を合わせた ID（'digestAlgorithm'）は保存・表示のときだけ作る。
data Algorithm = Sha256
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | アルゴリズムと、値の 16 進（小文字）。構成子は公開しない。
data Digest (p :: HashPurpose) = Digest {
    digestAlg :: Algorithm
    , digestHex :: Text
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | アルゴリズム ID（例：@sha256/evidence/1@）。
digestAlgorithm :: forall p. KnownPurpose p => Digest p -> Text
digestAlgorithm d = case digestAlg d of
    Sha256 -> sha256Algorithm (Proxy @p)


type ContentHash = Digest 'EvidencePurpose


type ObservationFingerprint = Digest 'ObservationPurpose


type TxDigest = Digest 'TxPurpose


type ManifestHash = Digest 'ManifestPurpose


type ObjectHash = Digest 'ObjectPurpose


type OriginalErasureSealDigest = Digest 'OriginalErasureSealPurpose


type OriginalErasureCheckpointDigest = Digest 'OriginalErasureCheckpointPurpose


sha256Algorithm :: forall p. KnownPurpose p => Proxy p -> Text
sha256Algorithm p = "sha256/" <> purposeLabel p <> "/1"


-- 16 進はその場で計算し終える（先送りにすると、ハッシュの対象のバイト列を持ち続ける）
sha256 :: ByteString -> Digest p
sha256 bytes = Digest Sha256 $! T.pack (show (Hash.hashWith Hash.SHA256 bytes))


sha256Text :: Text -> Digest p
sha256Text = sha256 . Text.encodeUtf8


-- | 保存された形（アルゴリズム ID と 16 進）から。読めない ID・用途の違う ID・桁の違う値は拒否する。
parseDigest :: forall p. KnownPurpose p => Text -> Text -> Maybe (Digest p)
parseDigest algorithm hex
    | algorithm == sha256Algorithm (Proxy @p) = parseSha256 hex
    | otherwise = Nothing


-- | 利用者が入力した SHA-256 の 16 進 64 桁（大文字も受け付け、小文字にそろえる）。
parseSha256 :: Text -> Maybe (Digest p)
parseSha256 raw
    | T.length raw == 64 && T.all isHex raw = Just (Digest Sha256 $! T.toLower raw)
    | otherwise = Nothing
    where
        isHex c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')


-- | 構造化した内容を連結する際の境界の符号化（長さ:値）。
frameFields :: [Text] -> Text
frameFields = T.concat . map (\value -> T.show (T.length value) <> ":" <> value)
