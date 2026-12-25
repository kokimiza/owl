{-# LANGUAGE OrPatterns #-}

-- | 証憑と記録の結び付き、証憑がないことの理由（集約の子）。
module Domain.Evidence.Link
    ( LinkId
    , LinkStatus (..)
    , EvidenceLink (..)
    , WaiverKind (..)
    , WaiverStatus (..)
    , EvidenceWaiver (..)
    , linkId
    , linkSubject
    , linkedEvidence
    , linkStatus
    , linkNote
    , waiverId
    , waiverSubject
    , waiverKind
    , waiverReason
    , waiverStatus
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Evidence.Record
import Domain.LegalRule.Ref (LegalRuleRef (..))
import Domain.Shared.Id
import Domain.Shared.Reason
import Domain.Shared.Ref


type LinkId = Id 'KLink


data LinkStatus = Linked | Unlinked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceLink = EvidenceLink {
    storedLinkId :: LinkId
    , storedLinkSubject :: EntityRef
    , storedLinkedEvidence :: EvidenceId
    , storedLinkStatus :: LinkStatus
    , storedLinkNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 証憑が存在しない理由（FR-EVD-007）。どれも保存義務を終わらせない（E7）。
data WaiverKind
    = NotRequired
    | Unobtainable
    | NotYetObtained
    | Lost
    | -- | 法令上の例外を適用した（帳簿が採用した規則と版。下書きは不可）
      LegalExceptionApplied LegalRuleRef
    deriving stock (Data, Eq, Generic, Ord, Show)


data WaiverStatus = InEffect | Revoked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceWaiver = EvidenceWaiver {
    storedWaiverId :: LinkId
    , storedWaiverSubject :: EntityRef
    , storedWaiverKind :: WaiverKind
    , storedWaiverReason :: Reason
    , storedWaiverStatus :: WaiverStatus
    }
    deriving stock (Data, Eq, Generic, Show)


linkId :: EvidenceLink -> LinkId
linkId = storedLinkId


linkSubject :: EvidenceLink -> EntityRef
linkSubject = storedLinkSubject


linkedEvidence :: EvidenceLink -> EvidenceId
linkedEvidence = storedLinkedEvidence


linkStatus :: EvidenceLink -> LinkStatus
linkStatus = storedLinkStatus


linkNote :: EvidenceLink -> Maybe Text
linkNote = storedLinkNote


waiverId :: EvidenceWaiver -> LinkId
waiverId = storedWaiverId


waiverSubject :: EvidenceWaiver -> EntityRef
waiverSubject = storedWaiverSubject


waiverKind :: EvidenceWaiver -> WaiverKind
waiverKind = storedWaiverKind


waiverReason :: EvidenceWaiver -> Reason
waiverReason = storedWaiverReason


waiverStatus :: EvidenceWaiver -> WaiverStatus
waiverStatus = storedWaiverStatus
