{-# LANGUAGE OrPatterns #-}

-- | 証憑のイベントと、その反映。
module Domain.Evidence.Event
    ( EvidenceEvent (..)
    , applyEvent
    , adoptOriginalName
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Evidence.Artifact
import Domain.Evidence.Document
import Domain.Evidence.Link
import Domain.Evidence.Record
import Domain.Evidence.State
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Reason


data EvidenceEvent
    = EvidenceAcquired Evidence
    | DocumentFieldsExtracted EvidenceId DocumentFields
    | DocumentFieldsConfirmed EvidenceId DocumentFields
    | EvidenceSuperseded EvidenceId EvidenceId Reason
    | EvidenceWithdrawn EvidenceId Reason
    | EvidenceLinked EvidenceLink
    | EvidenceUnlinked LinkId Reason
    | EvidenceWaived EvidenceWaiver
    | EvidenceWaiverRevoked LinkId Reason
    | EvidenceCounterpartyChanged EvidenceId (Maybe CounterpartyId) Reason
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: EvidenceState -> EvidenceEvent -> EvidenceState
applyEvent state = \case
    EvidenceAcquired e -> state {evidences = Map.insert (evidenceId e) e (evidences state)}
    DocumentFieldsExtracted i fields -> onEvidence i \e -> e {storedExtracted = Just fields}
    -- 今の内容と同じ確認は、履歴に足さない。並行した同じ確認が、当てる順によって一つにも二つにもならないようにする
    DocumentFieldsConfirmed i fields -> onEvidence i \e ->
        if take 1 (storedConfirmations e) == [fields]
            then e
            else e {storedConfirmations = fields : storedConfirmations e}
    EvidenceSuperseded old new reason -> setEvidenceStatus old (Superseded new reason)
    EvidenceWithdrawn i reason -> setEvidenceStatus i (Withdrawn reason)
    EvidenceLinked link -> state {links = Map.insert (linkId link) link (links state)}
    EvidenceUnlinked i reason -> state {links = Map.adjust (\link -> link {storedLinkStatus = Unlinked reason}) i (links state)}
    EvidenceWaived waiver -> state {waivers = Map.insert (waiverId waiver) waiver (waivers state)}
    EvidenceCounterpartyChanged i c _ -> onEvidence i \e -> e {storedCounterparty = c}
    EvidenceWaiverRevoked i reason ->
        state {
            waivers = Map.adjust (\waiver -> waiver {storedWaiverStatus = Revoked reason}) i (waivers state)
            }
    where
        setEvidenceStatus i status = onEvidence i \e -> e {storedEvidenceStatus = status}
        onEvidence i f = state {evidences = Map.adjust f i (evidences state)}


-- | 同じファイルを並行して登録した、もう一方のファイル名を示す。両方の記録は履歴に残る。
adoptOriginalName :: Evidence -> EvidenceState -> EvidenceState
adoptOriginalName other state = state {evidences = Map.adjust renamed (evidenceId other) (evidences state)}
    where
        renamed e =
            e {
                storedArtifact =
                    (storedArtifact e) {storedArtifactOriginalName = artifactOriginalName (originalArtifact other)}
                }
