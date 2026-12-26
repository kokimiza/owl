{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実の状態・イベントと、その反映（設計書 6.5）。
module Domain.Fact.State
    ( FactState (..)
    , emptyFactState
    , findFact
    , allFacts
    , allFactIds
    , findRevision
    , findFactLink
    , activeFactLinks
    , allFactLinks
    , FactEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Fact.Content
import Domain.Fact.Entity
import Domain.Fact.Link
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)


data FactState = FactState {
    facts :: !(Map FactId BusinessEvent)
    , discardedFacts :: !(Set FactId)
    , factLinks :: !(Map (Id 'KLink) FactLink)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyFactState :: FactState
emptyFactState = FactState Map.empty Set.empty Map.empty


findFact :: FactId -> FactState -> Maybe BusinessEvent
findFact i = Map.lookup i . facts


allFacts :: FactState -> [BusinessEvent]
allFacts = Map.elems . facts


-- | 事実の識別子（事実の中身をたどらない）。
allFactIds :: FactState -> [FactId]
allFactIds = Map.keys . facts


findRevision :: FactId -> Integer -> FactState -> Maybe Revision
findRevision i n state = find ((== n) . revisionNumber) . factRevisions =<< findFact i state


findFactLink :: Id 'KLink -> FactState -> Maybe FactLink
findFactLink i = Map.lookup i . factLinks


activeFactLinks :: FactState -> [FactLink]
activeFactLinks = filter ((== FactLinkActive) . factLinkStatus) . allFactLinks


-- | 取り消された関係も含むすべての関係（取消済みの関係も参照・説明できるように）。
allFactLinks :: FactState -> [FactLink]
allFactLinks = Map.elems . factLinks


data FactEvent
    = FactRecorded BusinessEvent
    | DraftFactEdited FactId FactContent
    | DraftFactDiscarded FactId
    | FactConfirmed FactId
    | FactRevised FactId Revision
    | FactRetracted FactId Reason KnownOn
    | FactsLinked FactLink
    | FactLinkRevoked (Id 'KLink) Reason
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: FactState -> FactEvent -> FactState
applyEvent state = \case
    FactRecorded fact -> state {facts = Map.insert (factId fact) fact (facts state)}
    DraftFactEdited i content ->
        changeFact i \fact -> fact {revisions = Revision 1 content Nothing (revisionKnownOn (currentRevision fact)) :| []}
    DraftFactDiscarded i -> state {facts = Map.delete i (facts state), discardedFacts = Set.insert i (discardedFacts state)}
    FactConfirmed i -> changeFact i (setStatus Confirmed)
    FactRevised i rev ->
        changeFact i \fact -> fact {revisions = rev NE.<| fact.revisions}
    FactRetracted i reason date -> changeFact i (setStatus (Retracted reason date))
    FactsLinked link -> state {factLinks = Map.insert (factLinkId link) link (factLinks state)}
    FactLinkRevoked i reason -> state {factLinks = Map.adjust (revoke reason) i (factLinks state)}
    where
        changeFact i f = state {facts = Map.adjust f i (facts state)}
        setStatus status fact = fact {recordedStatus = status}
        revoke reason (FactLink i from to relation value _) = FactLink i from to relation value (FactLinkRevokedStatus reason)
