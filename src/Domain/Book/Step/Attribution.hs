{- | 記録と、その本文が、書いた本人の名前になっているか（eyrie の設計書 8.11、AU6）。

使った権限が本人のものであることは、"Domain.Book.Step.Entitlement" が確かめ終えている。
-}
module Domain.Book.Step.Attribution (checkAttribution) where

import Control.Monad (unless, when)
import Data.Foldable (for_, toList)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorError (..))
import Domain.AgentActor (AgentEvent (..))
import Domain.Authority
import Domain.Authority.Speaker
import Domain.Book (BookError (..))
import Domain.Book.Step.Refusal
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..), actorsIn)
import Domain.Shared.Text (isBlank)


checkAttribution :: Standpoint c -> [DomainEvent] -> Either Refusal ()
checkAttribution at events = do
    case speaker at of
        SaidToBe name -> when (isBlank name) (refuse EmptyActorName)
        RegisteredAs p
            | isRegistered at p -> Right ()
            | any (Set.member (PersonOf p)) (Map.elems (enrolled (standing (backing at)))) ->
                refuse (RetiredActor p)
            | otherwise -> refuse (UnknownActor p)
    -- 二人の権限を使った記録は、一人の名前しか出せない。もう一人が隠れるので、断る
    for_ (toList (spokenFor uses')) \p ->
        unless (speaker at == RegisteredAs p) (Left (SpeaksForAnother p))
    for_ events \event -> do
        for_ (actorsIn event) \actor ->
            unless (maySign uses' (speaker at) actor) (Left (SignedAsAnother actor))
        for_ (decidingHuman event) \human ->
            unless (speaker at == RegisteredAs human) (Left (DecidedByAnother human))
    where
        uses' = used (backing at)
        refuse problem = Left (NotAllowed [BookActorError problem])
        decidingHuman = \case
            AgentEvent (AgentDraftApproved _ human _) -> Just human
            AgentEvent (AgentDraftRejected _ human _) -> Just human
            _ -> Nothing
