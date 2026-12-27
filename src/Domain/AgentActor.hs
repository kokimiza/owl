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
    , commandOf
    , AgentContext (..)
    , recordingContext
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

import Domain.Actor.Registry (ActorId)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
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
    agents :: !(Map AgentId AgentActor)
    , drafts :: !(Map AgentDraftId AgentDraft)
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


-- | そのイベントを生む操作。
commandOf :: AgentEvent -> AgentCommand
commandOf = \case
    AgentRegistered i input -> RegisterAgent i input
    AgentSuspendedEvent i reason -> SuspendAgent i reason
    AgentRevokedEvent i reason -> RevokeAgent i reason
    AgentDrafted d i permission day summary -> DraftByAgent d i permission day summary
    AgentDraftApproved d human day -> ApproveAgentDraft d human day
    AgentDraftRejected d human reason -> RejectAgentDraft d human reason


-- | 利用者には、停止した利用者も含む。停止の効き目は、記録を受け入れるかで決まる。
data AgentContext = AgentContext {
    isRegisteredActor :: ActorId -> Bool
    , hasSeenStop :: AgentId -> Bool
    -- ^ その停止か失効を、一つでも知っているか
    , hasSeenRevocation :: AgentId -> Bool
    }


-- | 記録するとき。帳簿にある停止と失効は、すべて知っている。
recordingContext :: (ActorId -> Bool) -> AgentContext
recordingContext registered = AgentContext registered (const True) (const True)


data AgentError
    = -- | 帳簿にいない利用者
      AgentHumanNotFound ActorId
    | AgentAlreadyRegistered AgentId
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


decide :: AgentContext -> AgentCommand -> AgentState -> Either [AgentError] [AgentEvent]
decide context command state = case command of
    RegisterAgent i input ->
        toEither $
            [AgentRegistered i input]
                <$ ( check (isNothing (findAgent i state)) (AgentAlreadyRegistered i)
                        *> check (not (isBlank (agentName input))) BlankAgentName
                        *> check (not (null (agentScope input))) EmptyAgentScope
                        *> registered (agentResponsible input)
                   )
    SuspendAgent i r -> withAgent i \a ->
        toEither $
            [AgentSuspendedEvent i r]
                <$ revocable i a
    RevokeAgent i r -> withAgent i \a ->
        toEither $
            [AgentRevokedEvent i r]
                <$ revocable i a
    DraftByAgent d i permission day summary -> withAgent i \a ->
        toEither $
            [AgentDrafted d i permission day summary]
                <$ ( check (isNothing (findDraft d state)) (DraftAlreadyExists d)
                        *> check
                            (agentActorStateKind a == AgentActive || not (hasSeenStop context i))
                            (AgentNotActive i)
                        *> check
                            (maybe True (day <=) (agentValidTo (agentActorInput a)))
                            (AgentExpired i)
                        *> check
                            (permission `elem` agentScope (agentActorInput a))
                            (AgentOutOfScope i permission)
                        *> check (not (isBlank summary)) BlankDraftSummary
                   )
    ApproveAgentDraft d human day ->
        withPendingDraft d $
            toEither ([AgentDraftApproved d human day] <$ registered human)
    RejectAgentDraft d human r ->
        withPendingDraft d $
            toEither ([AgentDraftRejected d human r] <$ registered human)
    where
        registered human = check (isRegisteredActor context human) (AgentHumanNotFound human)
        revocable i a =
            check
                (agentActorStateKind a /= AgentRevoked || not (hasSeenRevocation context i))
                (AgentAlreadyRevoked i)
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
    AgentSuspendedEvent i _ -> adjustAgent i (stop AgentSuspended)
    AgentRevokedEvent i _ -> adjustAgent i (stop AgentRevoked)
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
        -- 停止と失効が並行したら、厳しい方が残る
        stop kind a = a {agentActorStateKind = max kind (agentActorStateKind a)}
        adjustAgent i f = state {agents = Map.adjust f i (agents state)}
        adjustDraft d f = state {drafts = Map.adjust f d (drafts state)}
