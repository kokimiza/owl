{-# LANGUAGE OrPatterns #-}

-- | 証憑の記録の失敗。
module Domain.Evidence.Error
    ( EvidenceError (..)
    , mkContentHash
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Evidence.Artifact
import Domain.Evidence.Link
import Domain.Evidence.Record
import Domain.LegalRule.Ref (LegalRuleRef (..))
import Domain.Master.Counterparty (CounterpartyId, CounterpartyProblem)
import Domain.Shared.Digest (ContentHash, parseSha256)
import Domain.Shared.Ref


data EvidenceError
    = InvalidContentHash Text
    | DuplicateEvidenceId EvidenceId
    | DuplicateEvidence EvidenceId
    | DuplicateArtifactId ArtifactId
    | EmptyOriginalName
    | NegativeSize
    | EmptyDocumentKind
    | EmptyAcquisitionMethod
    | -- | スキャン情報が取得経路と合わない、又は解像度・階調が正でない（FR-SCN-001）
      InvalidScanInfo
    | EmptyDocumentFields
    | EvidenceNotFound EvidenceId
    | NotCurrent EvidenceId
    | SameEvidence EvidenceId
    | DuplicateLinkId LinkId
    | SubjectNotFound EntityRef
    | InvalidSubject EntityRef
    | AlreadyLinked LinkId
    | LinkNotFound LinkId
    | AlreadyUnlinked LinkId
    | AlreadyWaived LinkId
    | SubjectAlreadyEvidenced EntityRef
    | WaiverNotFound LinkId
    | AlreadyRevoked LinkId
    | -- | 帳簿が採用していない規則の版（確認状態が採用したものと違う場合も含む）
      UnadoptedLegalRule LegalRuleRef
    | DraftLegalRule LegalRuleRef
    | -- | 新しく関連付ける取引先が使えない（MS4）
      EvidenceCounterpartyUnavailable CounterpartyId CounterpartyProblem
    | EvidenceCounterpartyUnchanged EvidenceId
    deriving stock (Data, Eq, Generic, Show)


mkContentHash :: Text -> Either EvidenceError ContentHash
mkContentHash raw = maybe (Left (InvalidContentHash raw)) Right (parseSha256 raw)
