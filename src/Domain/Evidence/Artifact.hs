{-# LANGUAGE OrPatterns #-}

-- | 証憑の原本（内容のハッシュ・大きさ・形式・取得の記録）。
module Domain.Evidence.Artifact
    ( ArtifactId
    , OriginalArtifact (..)
    , artifactId
    , artifactHash
    , artifactSize
    , artifactMediaType
    , artifactOriginalName
    , artifactAcquisition
    , hashContent
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Evidence.Document
import Domain.Shared.Digest (ContentHash, sha256)
import Domain.Shared.Id


type ArtifactId = Id 'KArtifact


-- | 取得したままの原本（子エンティティ）。構成子は公開せず、証憑の取得でだけ作る。
data OriginalArtifact = OriginalArtifact {
    storedArtifactId :: ArtifactId
    , storedArtifactHash :: ContentHash
    , storedArtifactSize :: Integer
    , storedArtifactMediaType :: Text
    , storedArtifactOriginalName :: Text
    -- ^ 取得時のファイル名。識別子にしない
    , storedArtifactAcquisition :: Acquisition
    }
    deriving stock (Data, Eq, Generic, Show)


artifactId :: OriginalArtifact -> ArtifactId
artifactId = storedArtifactId


artifactHash :: OriginalArtifact -> ContentHash
artifactHash = storedArtifactHash


artifactSize :: OriginalArtifact -> Integer
artifactSize = storedArtifactSize


artifactMediaType :: OriginalArtifact -> Text
artifactMediaType = storedArtifactMediaType


artifactOriginalName :: OriginalArtifact -> Text
artifactOriginalName = storedArtifactOriginalName


artifactAcquisition :: OriginalArtifact -> Acquisition
artifactAcquisition = storedArtifactAcquisition


-- | 原本の SHA-256。
hashContent :: ByteString -> ContentHash
hashContent = sha256
