{-# LANGUAGE OrPatterns #-}

-- | 証憑の集約の状態と、その中の検索。
module Domain.Evidence.State
    ( SubjectEvidenceStatus (..)
    , EvidenceState (..)
    , emptyEvidenceState
    , findEvidence
    , findAllEvidence
    , findAllEvidenceIds
    , findEvidenceByHash
    , findLink
    , findAllLinks
    , findLinksOf
    , findWaiver
    , findAllWaivers
    , findActiveWaiver
    , activeEvidenceReferences
    , deriveSubjectEvidenceStatus
    , evidenceStatusOf
    , deriveEvidenceRequirementStatus
    )
where

import Data.Data (Data)
import Data.List (find)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Evidence.Link
import Domain.Evidence.Record
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Reason
import Domain.Shared.Ref


-- | ある記録の証憑の充足状態（FR-EVD-007）。未登録（NoEvidence）と、宣言済みの不要・取得不能を区別する。
data SubjectEvidenceStatus
    = Evidenced [EvidenceId]
    | Waived WaiverKind Reason
    | NoEvidence
    | EvidenceNotApplicable
    deriving stock (Data, Eq, Generic, Show)


data EvidenceState = EvidenceState {
    evidences :: !(Map EvidenceId Evidence)
    , links :: !(Map LinkId EvidenceLink)
    , waivers :: !(Map LinkId EvidenceWaiver)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyEvidenceState :: EvidenceState
emptyEvidenceState = EvidenceState Map.empty Map.empty Map.empty


findEvidence :: EvidenceId -> EvidenceState -> Maybe Evidence
findEvidence i = Map.lookup i . evidences


findAllEvidence :: EvidenceState -> [Evidence]
findAllEvidence = Map.elems . evidences


-- | 証憑の識別子（証憑の中身をたどらない）。
findAllEvidenceIds :: EvidenceState -> [EvidenceId]
findAllEvidenceIds = Map.keys . evidences


findEvidenceByHash :: ContentHash -> EvidenceState -> Maybe Evidence
findEvidenceByHash hash = find ((== hash) . contentHash) . Map.elems . evidences


findLink :: LinkId -> EvidenceState -> Maybe EvidenceLink
findLink i = Map.lookup i . links


-- | 解除された関連付けも含むすべての関連付け。
findAllLinks :: EvidenceState -> [EvidenceLink]
findAllLinks = Map.elems . links


findLinksOf :: EntityRef -> EvidenceState -> [EvidenceLink]
findLinksOf subject = filter isLinked . Map.elems . links
    where
        isLinked link = linkSubject link == subject && linkStatus link == Linked


findWaiver :: LinkId -> EvidenceState -> Maybe EvidenceWaiver
findWaiver i = Map.lookup i . waivers


-- | 撤回された宣言も含むすべての証憑不要・取得不能の宣言。
findAllWaivers :: EvidenceState -> [EvidenceWaiver]
findAllWaivers = Map.elems . waivers


findActiveWaiver :: EntityRef -> EvidenceState -> Maybe EvidenceWaiver
findActiveWaiver subject = find isActive . Map.elems . waivers
    where
        isActive waiver = waiverSubject waiver == subject && waiverStatus waiver == InEffect


activeEvidenceReferences :: EvidenceState -> [[EntityRef]]
activeEvidenceReferences state =
    [ [linkSubject link, RefEvidence (linkedEvidence link)]
    | link <- Map.elems (links state)
    , linkStatus link == Linked
    ]
        <> [[waiverSubject waiver] | waiver <- Map.elems (waivers state), waiverStatus waiver == InEffect]
        <> [ [RefEvidence (evidenceId e), RefEvidence related]
           | e <- Map.elems (evidences state)
           , Superseded related _ <- [evidenceStatus e]
           ]


deriveSubjectEvidenceStatus :: EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveSubjectEvidenceStatus = flip evidenceStatusOf


-- | 'deriveSubjectEvidenceStatus' を多くの対象に使うとき、証憑の状態だけを渡した関数を使い回す（索引を一度だけ作る）。
evidenceStatusOf :: EvidenceState -> EntityRef -> SubjectEvidenceStatus
evidenceStatusOf state = \subject -> case Map.lookup subject attached of
    Just current -> Evidenced current
    Nothing -> maybe NoEvidence (\w -> Waived (waiverKind w) (waiverReason w)) (Map.lookup subject waived)
    where
        attached =
            Map.fromListWith
                (flip (<>))
                [ (linkSubject link, [linkedEvidence link])
                | link <- Map.elems (links state)
                , linkStatus link == Linked
                , (evidenceStatus <$> findEvidence (linkedEvidence link) state) == Just Current
                ]
        waived =
            Map.fromListWith
                (\_ first -> first)
                [ (waiverSubject waiver, waiver)
                | waiver <- Map.elems (waivers state)
                , waiverStatus waiver == InEffect
                ]


deriveEvidenceRequirementStatus :: Bool -> EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveEvidenceRequirementStatus required subject state = case deriveSubjectEvidenceStatus subject state of
    NoEvidence | not required -> EvidenceNotApplicable
    status -> status
