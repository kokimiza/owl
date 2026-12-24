{- | エージェント主体（設計書 6.31）。

AI／エージェントが起票し人間が承認する分担の記録。エージェントの起票は
下書きとして保持し、確定には人間の利用者（'ActorId'）の承認が必須である
（AG1）。承認の主体は人間の 'ActorId' の型でしか表せず、エージェントが
承認者として表示される経路はない（AG3）。停止・失効・有効期限切れ・
許可範囲外の起票は拒否する（AG2）。

承継アクセスの仕組みは含まない。秘密は帳簿に記録しない。
-}
module Domain.AgentActor
    ( AgentId
    , AgentDraftId
    , AgentPermission (..)
    , AgentInput (..)
    , AgentActor
    , agentActorId
    , agentActorInput
    , agentActorStateKind
    , AgentStateKind (..)
    , AgentDraft
    , draftIdOf
    , draftStatus
    , DraftStatus (..)
    , DraftParties (..)
    , draftParties
    , AgentState
    , emptyAgents
    , findAgent
    , findAllAgents
    , findDraft
    , findAllDrafts
    , AgentCommand (..)
    , AgentEvent (..)
    , AgentError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Actor.Registry (ActorId)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


type AgentId = Id 'KAgentActor


type AgentDraftId = Id 'KAgentDraft


-- | エージェントに許可する操作の範囲（6.31.2）。
data AgentPermission
    = DraftFact
    | DraftJournal
    | ProposeDecision
    | ReadOnly
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data AgentInput = AgentInput {
    agentName :: Text
    , agentResponsible :: ActorId
    -- ^ 運用する人間の利用者
    , agentScope :: [AgentPermission]
    , agentValidTo :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


data AgentStateKind = AgentActive | AgentSuspended | AgentRevoked
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data AgentActor = AgentActor {
    agentActorId :: AgentId
    , agentActorInput :: AgentInput
    , agentActorStateKind :: AgentStateKind
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 下書きの状態。承認・却下は人間の利用者だけが行える。
data DraftStatus
    = DraftPending
    | DraftApproved ActorId Day
    | DraftRejected ActorId Reason
    deriving stock (Data, Eq, Generic, Show)


data AgentDraft = AgentDraft {
    draftIdOf :: AgentDraftId
    , draftAgent :: AgentId
    , draftPermission :: AgentPermission
    , draftOn :: Day
    , draftSummary :: Text
    , draftStatus :: DraftStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 起票者と承認者の組。どちらか一方だけを表示しない（6.31.1）。
data DraftParties = DraftParties {
    draftingAgent :: AgentId
    , approvingHuman :: Maybe ActorId
    }
    deriving stock (Data, Eq, Generic, Show)


draftParties :: AgentDraft -> DraftParties
draftParties d = DraftParties (draftAgent d) $ case draftStatus d of
    DraftApproved human _ -> Just human
    DraftRejected human _ -> Just human
    DraftPending -> Nothing


data AgentState = AgentState {
    agents :: Map AgentId AgentActor
    , drafts :: Map AgentDraftId AgentDraft
    }
    deriving stock (Data, Eq, Generic, Show)


emptyAgents :: AgentState
emptyAgents = AgentState Map.empty Map.empty


findAgent :: AgentId -> AgentState -> Maybe AgentActor
findAgent i = Map.lookup i . agents


findAllAgents :: AgentState -> [AgentActor]
findAllAgents = Map.elems . agents


findDraft :: AgentDraftId -> AgentState -> Maybe AgentDraft
findDraft i = Map.lookup i . drafts


findAllDrafts :: AgentState -> [AgentDraft]
findAllDrafts = Map.elems . drafts


data AgentCommand
    = RegisterAgent AgentId AgentInput
    | SuspendAgent AgentId Reason
    | RevokeAgent AgentId Reason
    | DraftByAgent AgentDraftId AgentId AgentPermission Day Text
    | ApproveAgentDraft AgentDraftId ActorId Day
    | RejectAgentDraft AgentDraftId ActorId Reason
    deriving stock (Data, Eq, Generic, Show)


data AgentEvent
    = AgentRegistered AgentId AgentInput
    | AgentSuspendedEvent AgentId Reason
    | AgentRevokedEvent AgentId Reason
    | AgentDrafted {
        draftedId :: AgentDraftId
        , draftedBy :: AgentId
        , draftedUnder :: AgentPermission
        , draftedOn :: Day
        , draftedSummary :: Text
        }
    | AgentDraftApproved AgentDraftId ActorId Day
    | AgentDraftRejected AgentDraftId ActorId Reason
    deriving stock (Data, Eq, Generic, Show)


data AgentError
    = AgentAlreadyRegistered AgentId
    | AgentNotFound AgentId
    | BlankAgentName
    | EmptyAgentScope
    | AgentNotActive AgentId
    | AgentExpired AgentId
    | AgentOutOfScope AgentId AgentPermission
    | AgentAlreadyRevoked AgentId
    | DraftAlreadyExists AgentDraftId
    | DraftNotFound AgentDraftId
    | BlankDraftSummary
    | DraftAlreadyDecided AgentDraftId
    deriving stock (Data, Eq, Generic, Show)


decide :: AgentCommand -> AgentState -> Either [AgentError] [AgentEvent]
decide command state = case command of
    RegisterAgent i input ->
        toEither $
            [AgentRegistered i input]
                <$ ( check (isNothing (findAgent i state)) (AgentAlreadyRegistered i)
                        *> check (not (blank (agentName input))) BlankAgentName
                        *> check (not (null (agentScope input))) EmptyAgentScope
                   )
    SuspendAgent i r -> withAgent i \a ->
        toEither $
            [AgentSuspendedEvent i r]
                <$ check (agentActorStateKind a /= AgentRevoked) (AgentAlreadyRevoked i)
    RevokeAgent i r -> withAgent i \a ->
        toEither $
            [AgentRevokedEvent i r]
                <$ check (agentActorStateKind a /= AgentRevoked) (AgentAlreadyRevoked i)
    DraftByAgent d i permission day summary -> withAgent i \a ->
        toEither $
            [AgentDrafted d i permission day summary]
                <$ ( check (isNothing (findDraft d state)) (DraftAlreadyExists d)
                        *> check (agentActorStateKind a == AgentActive) (AgentNotActive i)
                        *> check
                            (maybe True (day <=) (agentValidTo (agentActorInput a)))
                            (AgentExpired i)
                        *> check
                            (permission `elem` agentScope (agentActorInput a))
                            (AgentOutOfScope i permission)
                        *> check (not (blank summary)) BlankDraftSummary
                   )
    ApproveAgentDraft d human day ->
        withPendingDraft d $
            Right [AgentDraftApproved d human day]
    RejectAgentDraft d human r ->
        withPendingDraft d $
            Right [AgentDraftRejected d human r]
    where
        blank = T.null . T.strip
        withAgent i k = maybe (Left [AgentNotFound i]) k (findAgent i state)
        withPendingDraft d k = case findDraft d state of
            Nothing -> Left [DraftNotFound d]
            Just draft
                | draftStatus draft == DraftPending -> k
                | otherwise -> Left [DraftAlreadyDecided d]


applyEvent :: AgentState -> AgentEvent -> AgentState
applyEvent state = \case
    AgentRegistered i input ->
        state {agents = Map.insert i (AgentActor i input AgentActive) (agents state)}
    AgentSuspendedEvent i _ -> adjustAgent i (\a -> a {agentActorStateKind = AgentSuspended})
    AgentRevokedEvent i _ -> adjustAgent i (\a -> a {agentActorStateKind = AgentRevoked})
    AgentDrafted d i permission day summary ->
        state {
            drafts =
                Map.insert d (AgentDraft d i permission day summary DraftPending) (drafts state)
            }
    AgentDraftApproved d human day ->
        adjustDraft d (\draft -> draft {draftStatus = DraftApproved human day})
    AgentDraftRejected d human r ->
        adjustDraft d (\draft -> draft {draftStatus = DraftRejected human r})
    where
        adjustAgent i f = state {agents = Map.adjust f i (agents state)}
        adjustDraft d f = state {drafts = Map.adjust f d (drafts state)}
