{-# LANGUAGE OrPatterns #-}

-- | 証憑の取得と記載事項の確認の判断。
module Domain.Evidence.Registration
    ( EvidenceContext (..)
    , validateCounterparty
    , acquireEvidence
    , validateFields
    , validateCurrent
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (isNothing)

import Data.Map.Strict qualified as Map

import Domain.Evidence.Artifact
import Domain.Evidence.Document
import Domain.Evidence.Error
import Domain.Evidence.Event
import Domain.Evidence.Record
import Domain.Evidence.State
import Domain.LegalRule.Ref (LegalRuleRef (..), RuleId, RuleVersion)
import Domain.Master.Counterparty (CounterpartyId, CounterpartyState, findCounterpartyProblemOn)
import Domain.Shared.Occasion
import Domain.Shared.Ref
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation


data EvidenceContext = EvidenceContext {
    subjectExists :: EntityRef -> Bool
    , adoptedRuleRef :: RuleId -> RuleVersion -> Maybe LegalRuleRef
    -- ^ 帳簿が採用した規則の版（6.19.1）
    , evidenceCounterparties :: CounterpartyState
    -- ^ 証憑の取引先の参照先（MS4）
    , evidenceOccasion :: Occasion
    }


-- | 結ぶ取引先は、登録があり有効であること（MS4）。
validateCounterparty :: EvidenceContext -> Maybe CounterpartyId -> Validation [EvidenceError] ()
validateCounterparty ctx = \case
    Just x
        | Just p <- findCounterpartyProblemOn (evidenceOccasion ctx) x (evidenceCounterparties ctx) ->
            failure [EvidenceCounterpartyUnavailable x p]
    _ -> ok ()


acquireEvidence
    :: EvidenceContext
    -> EvidenceState
    -> EvidenceId
    -> EvidenceInput
    -> Validation [EvidenceError] EvidenceEvent
acquireEvidence ctx state i input =
    EvidenceAcquired
        ( Evidence {
            storedEvidenceId = i
            , storedKind = eiKind input
            , storedNote = eiNote input
            , storedCounterparty = eiCounterparty input
            , storedArtifact =
                OriginalArtifact {
                    storedArtifactId = eiArtifact input
                    , storedArtifactHash = eiHash input
                    , storedArtifactSize = eiSize input
                    , storedArtifactMediaType = eiMediaType input
                    , storedArtifactOriginalName = eiOriginalName input
                    , storedArtifactAcquisition = eiAcquisition input
                    }
            , storedExtracted = Nothing
            , storedConfirmations = []
            , storedEvidenceStatus = Current
            }
        )
        <$ ( check (isNothing (findEvidence i state)) (DuplicateEvidenceId i)
                *> traverse_
                    (failure . pure . DuplicateEvidence . evidenceId)
                    (findEvidenceByHash (eiHash input) state)
                *> check
                    (eiArtifact input `notElem` map (artifactId . storedArtifact) (Map.elems (evidences state)))
                    (DuplicateArtifactId (eiArtifact input))
                *> check (named (eiOriginalName input)) EmptyOriginalName
                *> check (eiSize input >= 0) NegativeSize
                *> check (case eiKind input of OtherBusinessDocument k -> named k; _ -> True) EmptyDocumentKind
                *> check
                    (case acquisitionMethod (eiAcquisition input) of OtherAcquisition m -> named m; _ -> True)
                    EmptyAcquisitionMethod
                *> check (validScan (eiAcquisition input)) InvalidScanInfo
                *> validateCounterparty ctx (eiCounterparty input)
           )
    where
        named = not . isBlank


-- | 記載事項は、存在する証憑について、何か一つは書いてあるときだけ記録する（取下げ・置換の後も記録できる）。
validateFields :: EvidenceState -> EvidenceId -> DocumentFields -> Validation [EvidenceError] ()
validateFields state i fields =
    check (Map.member i (evidences state)) (EvidenceNotFound i)
        *> check (fields /= noDocumentFields) EmptyDocumentFields


validateCurrent :: EvidenceState -> EvidenceId -> Validation [EvidenceError] ()
validateCurrent state i = case findEvidence i state of
    Nothing -> failure [EvidenceNotFound i]
    Just evidence -> check (evidenceStatus evidence == Current) (NotCurrent i)
