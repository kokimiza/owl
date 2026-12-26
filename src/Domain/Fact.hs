{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実・その改訂と関係（設計書 6.5）。
module Domain.Fact
    ( FactId
    , FactDates (..)
    , FactKind (..)
    , FactContent (..)
    , FactOrigin (..)
    , InitialFactStatus (..)
    , FactStatus (..)
    , KnownOn (..)
    , KnowledgeInput (..)
    , knownOn
    , revisionKnownOn
    , RevisionKind (..)
    , revisionKind
    , Revision
    , revisionNumber
    , revisionContent
    , revisionReason
    , BusinessEvent
    , factId
    , factDate
    , factOrigin
    , factStatus
    , isRetracted
    , factRevisions
    , currentRevision
    , FactRelationKind (..)
    , FactLinkStatus (..)
    , FactLink
    , factLinkId
    , factLinkFrom
    , factLinkTo
    , factLinkKind
    , factLinkAmount
    , factLinkStatus
    , FactState
    , emptyFactState
    , findFact
    , allFacts
    , allFactIds
    , findRevision
    , findFactLink
    , activeFactLinks
    , allFactLinks
    , FactContext (..)
    , FactCommand (..)
    , FactEvent (..)
    , FactError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Fact.Content
import Domain.Fact.Entity
import Domain.Fact.Error
import Domain.Fact.FactService
import Domain.Fact.Link
import Domain.Fact.LinkService
import Domain.Fact.State
import Domain.Shared.Id
import Domain.Shared.Money (Money)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


data FactCommand
    = RecordFact KnowledgeInput FactId InitialFactStatus FactOrigin FactContent
    | EditDraftFact FactId FactContent
    | DiscardDraftFact FactId
    | ConfirmFact FactId
    | ReviseFact KnowledgeInput FactId RevisionKind FactContent Reason
    | RetractFact KnowledgeInput FactId Reason
    | LinkFacts (Id 'KLink) FactId FactId FactRelationKind (Maybe Money)
    | RevokeFactLink (Id 'KLink) Reason
    deriving stock (Data, Eq, Generic, Show)


decide :: FactContext -> FactCommand -> FactState -> Either [FactError] [FactEvent]
decide ctx command state = fmap (: []) . toEither $ case command of
    RecordFact input i initial origin content ->
        recordFact ctx state i initial origin content <* newCounterparty i content <*> knownOn input
    EditDraftFact i content ->
        DraftFactEdited i content
            <$ validateFactStatus state Draft FactNotDraft i
            <* newCounterparty i content
    DiscardDraftFact i -> DraftFactDiscarded i <$ validateFactStatus state Draft FactNotDraft i
    ConfirmFact i -> FactConfirmed i <$ validateFactStatus state Draft FactNotDraft i
    ReviseFact input i change content reason ->
        reviseFact change content reason
            <$> validateFactStatus state Confirmed FactNotConfirmed i
            <* newCounterparty i content
            <*> knownOn input
    RetractFact input i reason ->
        FactRetracted i reason <$ validateFactStatus state Confirmed FactNotConfirmed i <*> knownOn input
    LinkFacts i from to relation value -> linkFacts state i from to relation value
    RevokeFactLink i reason -> revokeFactLink state i reason
    where
        newCounterparty = validateNewCounterparty ctx state
