{-# LANGUAGE OrPatterns #-}

{- | 証憑（設計書 6.3, FR-EVD-*）。

集約は 3 つ：証憑そのもの（'Evidence'）、記録との関連付け（'EvidenceLink'）、証憑が存在しない理由の宣言（'EvidenceWaiver'）。
どれも消さず、状態の変化（置換・取下げ・関連付けの解除・宣言の取消）を理由とともに残す。

証憑は業務上の書類（種類と記載事項）と、取得したままの原本（'OriginalArtifact'、子エンティティ）を持つ。
原本は取得のときに一度だけ作り、置き換えない（訂正版は新しい証憑にする）。記載事項は、自動で抽出した値と
利用者が確認した値を分けて持ち、確認の訂正は新しい確認として前の確認を残す。
関連付けの対象が存在するかは他の集約を読む必要があるため、文脈から受け取る関数で判断する。
-}
module Domain.Evidence
    ( EvidenceId
    , LinkId
    , ContentHash
    , mkContentHash
    , hashContent
    , ArtifactId
    , DocumentKind (..)
    , AcquisitionMethod (..)
    , ScanColor (..)
    , ScanInfo (..)
    , Acquisition (..)
    , EvidenceInput (..)
    , electronicOriginal
    , mediaTypeExtension
    , EvidenceStatus (..)
    , OriginalArtifact
    , artifactId
    , artifactHash
    , artifactSize
    , artifactMediaType
    , artifactOriginalName
    , artifactAcquisition
    , DocumentFields (..)
    , TaxRateAmount (..)
    , noDocumentFields
    , FieldReading (..)
    , Evidence
    , evidenceId
    , originalArtifact
    , registrationOf
    , registeredLike
    , contentHash
    , evidenceKind
    , documentKindCode
    , documentKindFromCode
    , standardDocumentKinds
    , evidenceNote
    , evidenceCounterparty
    , evidenceStatus
    , extractedFields
    , fieldConfirmations
    , readField
    , isUnconfirmed
    , awaitsConfirmation
    , SearchItem (..)
    , unsearchableItems
    , LinkStatus (..)
    , EvidenceLink
    , linkId
    , linkSubject
    , linkedEvidence
    , linkStatus
    , linkNote
    , WaiverKind (..)
    , WaiverStatus (..)
    , EvidenceWaiver
    , waiverId
    , waiverSubject
    , waiverKind
    , waiverReason
    , waiverStatus
    , SubjectEvidenceStatus (..)
    , EvidenceState
    , emptyEvidenceState
    , findEvidence
    , findAllEvidence
    , findAllEvidenceIds
    , findEvidenceByHash
    , findLink
    , findAllLinks
    , findWaiver
    , findAllWaivers
    , findLinksOf
    , deriveSubjectEvidenceStatus
    , evidenceStatusOf
    , deriveEvidenceRequirementStatus
    , FileStatus (..)
    , checkEvidence
    , activeEvidenceReferences
    , EvidenceContext (..)
    , EvidenceCommand (..)
    , EvidenceEvent (..)
    , EvidenceError (..)
    , decide
    , commandOf
    , applyEvent
    , adoptRegistration
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Evidence.Artifact
import Domain.Evidence.Check
import Domain.Evidence.Document
import Domain.Evidence.Error
import Domain.Evidence.Event
import Domain.Evidence.Link
import Domain.Evidence.LinkService
import Domain.Evidence.MediaType
import Domain.Evidence.Record
import Domain.Evidence.Registration
import Domain.Evidence.State
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Reason
import Domain.Shared.Ref
import Domain.Shared.Validation


data EvidenceCommand
    = AcquireEvidence EvidenceId EvidenceInput
    | -- | 自動で抽出した記載事項
      RecordDocumentFields EvidenceId DocumentFields
    | -- | 利用者が確認した記載事項
      ConfirmDocumentFields EvidenceId DocumentFields
    | -- | 旧証憑、新証憑、理由
      SupersedeEvidence EvidenceId EvidenceId Reason
    | WithdrawEvidence EvidenceId Reason
    | LinkEvidence LinkId EntityRef EvidenceId
    | LinkEvidenceWithNote LinkId EntityRef EvidenceId Text
    | UnlinkEvidence LinkId Reason
    | WaiveEvidence LinkId EntityRef WaiverKind Reason
    | RevokeWaiver LinkId Reason
    | -- | 取引先マスタへの関連付けの変更（外すときは 'Nothing'）
      ChangeEvidenceCounterparty EvidenceId (Maybe CounterpartyId) Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: EvidenceContext -> EvidenceCommand -> EvidenceState -> Either [EvidenceError] [EvidenceEvent]
decide ctx command state = fmap (: []) . toEither $ case command of
    AcquireEvidence i input -> acquireEvidence ctx state i input
    RecordDocumentFields i fields -> DocumentFieldsExtracted i fields <$ validateFields state i fields
    ConfirmDocumentFields i fields -> DocumentFieldsConfirmed i fields <$ validateFields state i fields
    SupersedeEvidence old new reason ->
        EvidenceSuperseded old new reason
            <$ (check (old /= new) (SameEvidence old) *> validateCurrent state old *> validateCurrent state new)
    WithdrawEvidence i reason -> EvidenceWithdrawn i reason <$ validateCurrent state i
    LinkEvidence i subject e -> linkEvidence ctx state i subject e Nothing
    LinkEvidenceWithNote i subject e note -> linkEvidence ctx state i subject e (Just note)
    UnlinkEvidence i reason -> unlinkEvidence state i reason
    WaiveEvidence i subject kind reason -> waiveEvidence ctx state i subject kind reason
    RevokeWaiver i reason -> revokeWaiver state i reason
    ChangeEvidenceCounterparty i c r -> case findEvidence i state of
        Nothing -> failure [EvidenceNotFound i]
        Just e ->
            EvidenceCounterpartyChanged i c r <$ (validateChanged *> validateCounterparty ctx c)
            where
                validateChanged = check (evidenceCounterparty e /= c) (EvidenceCounterpartyUnchanged i)


-- | イベントを記録した操作。記録を受け取ったときに、同じ判断をやり直すために使う。
commandOf :: EvidenceEvent -> EvidenceCommand
commandOf = \case
    EvidenceAcquired e ->
        AcquireEvidence
            (evidenceId e)
            EvidenceInput {
                eiArtifact = artifactId (originalArtifact e)
                , eiHash = contentHash e
                , eiSize = artifactSize (originalArtifact e)
                , eiMediaType = artifactMediaType (originalArtifact e)
                , eiOriginalName = artifactOriginalName (originalArtifact e)
                , eiAcquisition = artifactAcquisition (originalArtifact e)
                , eiKind = evidenceKind e
                , eiCounterparty = evidenceCounterparty e
                , eiNote = evidenceNote e
                }
    DocumentFieldsExtracted i fields -> RecordDocumentFields i fields
    DocumentFieldsConfirmed i fields -> ConfirmDocumentFields i fields
    EvidenceSuperseded old new reason -> SupersedeEvidence old new reason
    EvidenceWithdrawn i reason -> WithdrawEvidence i reason
    EvidenceLinked link ->
        maybe
            (LinkEvidence (linkId link) (linkSubject link) (linkedEvidence link))
            (LinkEvidenceWithNote (linkId link) (linkSubject link) (linkedEvidence link))
            (linkNote link)
    EvidenceUnlinked i reason -> UnlinkEvidence i reason
    EvidenceWaived waiver ->
        WaiveEvidence (waiverId waiver) (waiverSubject waiver) (waiverKind waiver) (waiverReason waiver)
    EvidenceWaiverRevoked i reason -> RevokeWaiver i reason
    EvidenceCounterpartyChanged i counterparty reason -> ChangeEvidenceCounterparty i counterparty reason
