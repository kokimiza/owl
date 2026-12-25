{-# LANGUAGE OrPatterns #-}

-- | 証憑（集約の子）。原本・記載事項の確認・差替や取下げの状態を持つ。
module Domain.Evidence.Record
    ( EvidenceId
    , EvidenceInput (..)
    , FieldReading (..)
    , EvidenceStatus (..)
    , Evidence (..)
    , evidenceId
    , originalArtifact
    , contentHash
    , evidenceKind
    , evidenceNote
    , evidenceCounterparty
    , extractedFields
    , fieldConfirmations
    , readField
    , evidenceStatus
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Evidence.Artifact
import Domain.Evidence.Document
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Id
import Domain.Shared.Reason


type EvidenceId = Id 'KEvidence


-- | 取得した原本。ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceInput = EvidenceInput {
    eiArtifact :: ArtifactId
    , eiHash :: ContentHash
    , eiSize :: Integer
    , eiMediaType :: Text
    , eiOriginalName :: Text
    , eiAcquisition :: Acquisition
    , eiKind :: DocumentKind
    , eiCounterparty :: Maybe CounterpartyId
    -- ^ 取引先マスタの項目。書類に書かれた名称（'dfCounterpartyName'）とは別に持つ
    , eiNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 記載事項の一項目の読み。利用者が確認していない抽出値を、確認済みとして扱わない。
data FieldReading a = ConfirmedValue a | UnconfirmedValue a | NotRecorded
    deriving stock (Eq, Show)


data EvidenceStatus = Current | Superseded EvidenceId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


data Evidence = Evidence {
    storedEvidenceId :: EvidenceId
    , storedKind :: DocumentKind
    , storedNote :: Maybe Text
    , storedCounterparty :: Maybe CounterpartyId
    -- ^ 取引先マスタへの参照。書類の原文（'dfCounterpartyName'）とは別（FR-MST-004）
    , storedArtifact :: OriginalArtifact
    , storedExtracted :: Maybe DocumentFields
    , storedConfirmations :: [DocumentFields]
    -- ^ 新しい確認が先頭
    , storedEvidenceStatus :: EvidenceStatus
    }
    deriving stock (Data, Eq, Generic, Show)


evidenceId :: Evidence -> EvidenceId
evidenceId = storedEvidenceId


originalArtifact :: Evidence -> OriginalArtifact
originalArtifact = storedArtifact


contentHash :: Evidence -> ContentHash
contentHash = artifactHash . storedArtifact


evidenceKind :: Evidence -> DocumentKind
evidenceKind = storedKind


evidenceNote :: Evidence -> Maybe Text
evidenceNote = storedNote


evidenceCounterparty :: Evidence -> Maybe CounterpartyId
evidenceCounterparty = storedCounterparty


extractedFields :: Evidence -> Maybe DocumentFields
extractedFields = storedExtracted


-- | 利用者の確認の履歴（新しいものが先頭）。訂正しても前の確認は残る（E6）。
fieldConfirmations :: Evidence -> [DocumentFields]
fieldConfirmations = storedConfirmations


-- | 一項目の読み。確認があれば最新の確認だけを見る（確認で空にした項目に抽出値を持ち出さない）。
readField :: (DocumentFields -> Maybe a) -> Evidence -> FieldReading a
readField field e = case storedConfirmations e of
    latest : _ -> maybe NotRecorded ConfirmedValue (field latest)
    [] -> maybe NotRecorded UnconfirmedValue (storedExtracted e >>= field)


evidenceStatus :: Evidence -> EvidenceStatus
evidenceStatus = storedEvidenceStatus
