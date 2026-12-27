{-# LANGUAGE OrPatterns #-}

-- | 結び付けと、証憑がないことの理由の判断。対象の記録の存在を文脈で確かめる。
module Domain.Evidence.LinkService
    ( validateSubject
    , validateLinkId
    , linkEvidence
    , unlinkEvidence
    , waiveEvidence
    , validateWaiverKind
    , revokeWaiver
    )
where

import Data.Foldable (traverse_)
import Data.List (find)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Evidence.Error
import Domain.Evidence.Event
import Domain.Evidence.Link
import Domain.Evidence.Record
import Domain.Evidence.Registration
import Domain.Evidence.State
import Domain.LegalRule.Ref (LegalRuleRef (..), ReviewStatus (..))
import Domain.Shared.Occasion
import Domain.Shared.Reason
import Domain.Shared.Ref
import Domain.Shared.Validation


validateSubject :: EvidenceContext -> EntityRef -> Validation [EvidenceError] ()
validateSubject ctx subject
    | allowed = check (subjectExists ctx subject) (SubjectNotFound subject)
    | otherwise = failure [InvalidSubject subject]
    where
        allowed = case subject of
            RefAssessment _ -> True
            RefFact _ -> True
            RefDecision _ -> True
            RefJournal _ -> True
            RefLine _ -> True
            RefReconciliation _ -> True
            RefResource _ -> True
            _ -> False


validateLinkId :: EvidenceState -> LinkId -> Validation [EvidenceError] ()
validateLinkId state i =
    check (Map.notMember i (links state) && Map.notMember i (waivers state)) (DuplicateLinkId i)


linkEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> EvidenceId
    -> Maybe Text
    -> Validation [EvidenceError] EvidenceEvent
linkEvidence ctx state i subject e note =
    EvidenceLinked (EvidenceLink i subject e Linked note)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> validateLinkable
                *> traverse_ (failure . pure . AlreadyLinked . linkId) existing
           )
    where
        -- 書いた人の知らないうちに取り下げられた証憑でも、受け取った関連付けは断らない
        validateLinkable = case evidenceOccasion ctx of
            Recording -> validateCurrent state e
            Receiving -> check (Map.member e (evidences state)) (EvidenceNotFound e)
        existing = find ((== e) . linkedEvidence) (findLinksOf subject state)


unlinkEvidence :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
unlinkEvidence state i reason = case findLink i state of
    Nothing -> failure [LinkNotFound i]
    Just link -> EvidenceUnlinked i reason <$ check (linkStatus link == Linked) (AlreadyUnlinked i)


waiveEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> WaiverKind
    -> Reason
    -> Validation [EvidenceError] EvidenceEvent
waiveEvidence ctx state i subject kind reason =
    EvidenceWaived (EvidenceWaiver i subject kind reason InEffect)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> traverse_ (failure . pure . AlreadyWaived . waiverId) (findActiveWaiver subject state)
                *> check noEvidence (SubjectAlreadyEvidenced subject)
                *> validateWaiverKind ctx kind
           )
    where
        -- 並行して付いた証憑があっても、受け取った宣言は断らない。有効な証憑があれば、そちらを使う
        noEvidence =
            evidenceOccasion ctx == Receiving || case deriveSubjectEvidenceStatus subject state of
                Evidenced _ -> False
                _ -> True


-- | 法令上の例外は、帳簿が採用した確認済みの規則の版だけを根拠にできる（FR-RUL-003, FR-RUL-005）。
validateWaiverKind :: EvidenceContext -> WaiverKind -> Validation [EvidenceError] ()
validateWaiverKind ctx = \case
    LegalExceptionApplied ref@(LegalRuleRef i v status)
        | adoptedRuleRef ctx i v /= Just ref -> failure [UnadoptedLegalRule ref]
        | status == Draft -> failure [DraftLegalRule ref]
    _ -> ok ()


revokeWaiver :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
revokeWaiver state i reason = case findWaiver i state of
    Nothing -> failure [WaiverNotFound i]
    Just waiver -> EvidenceWaiverRevoked i reason <$ check (waiverStatus waiver == InEffect) (AlreadyRevoked i)
