-- | 届いた AI エージェントの記録の、やり直し（eyrie の設計書 8.4「AI エージェント」）。
module Domain.Book.Step.Agent (redecideAgent) where

import Data.Bifunctor (bimap)

import Domain.AgentActor hiding (applyEvent)
import Domain.Book (BookError (..))
import Domain.Book.State
import Domain.Book.Step.Writers (Premise (..))
import Domain.Event

import Domain.Book.Context qualified as Context


{- | @knewAny@ は、その停止・失効を、書いた人が一つでも知っていたか。

知らずに作った下書きと、知らずに重ねた停止・失効は断らない。効き目は人が承認するまで出ず、停止は厳しい方が残る。
-}
redecideAgent :: (Premise -> Bool) -> AgentEvent -> BookState -> Either [BookError] [DomainEvent]
redecideAgent knewAny event state =
    bimap (map BookAgentError) (map AgentEvent) (decide context (commandOf event) (bookAgents state))
    where
        context =
            AgentContext {
                isRegisteredActor = Context.isRegisteredActor state
                , hasSeenStop = knewAny . OfAgentStop
                , hasSeenRevocation = knewAny . OfAgentRevocation
                }
