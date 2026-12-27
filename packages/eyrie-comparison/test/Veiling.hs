-- | イベントを eyrie の文書に替え、規則に渡す形で読み直す。抹消できる値は、中身の代わりに、記録と番号を示す目印になる（FR-EYR-030）。eyrie が規則に渡すのは、この形だけである。
module Veiling
    ( veil
    , veiledAlone
    , kindOf
    )
where

import Control.Monad (foldM)
import Control.Monad.State.Strict (evalState, state)
import Data.Data (Data, gmapQ, showConstr, toConstr)
import Domain.Book
import Domain.Book.Step (Judged (..), Refusal (..))
import Domain.Event (DomainEvent)
import Eyrie (CommitId, ValueRef (..))
import Eyrie.Testing.Scenario (sampleId)
import Infrastructure.Codec.Document (fromDocument, markOf, toDocument)
import Test.QuickCheck

import Domain.Book.Step qualified as Owl

import Steps


veil :: CommitId -> [DomainEvent] -> Either String [DomainEvent]
veil name events = do
    documents <- traverse toDocument events
    traverse (fromDocument (Right . markOf)) (evalState (traverse (traverse (const next)) documents) 0)
    where
        next = state \n -> (ValueRef name n, n + 1)


{- | 一台で順に書く。書く者は中身の見える状態で操作し、規則には目印だけを渡す。
最初に断られた記録と、その理由を返す。
-}
veiledAlone
    :: (CommitId -> BookState -> Gen [BookCommand])
    -> Judged CommitId
    -> Gen (Either ([DomainEvent], Refusal) (Judged CommitId))
veiledAlone commandsOf base = do
    count <- chooseInt (3, 8)
    fmap snd <$> foldM grow (Right (judgedBook base, base)) (map sampleId [1 .. count])
    where
        grow (Left refused) _ = pure (Left refused)
        grow (Right (seen, judged)) name =
            maybe (Right (seen, judged)) (apply seen judged name) <$> firstAllowed seen (commandsOf name seen)
        apply seen judged name events = do
            veiled <- either (error . ("fixture: " <>)) Right (veil name events)
            either
                (Left . (events,))
                (Right . (foldl' applyEvent seen events,))
                (Owl.step (Owl.Standpoint name (const True) Nothing) veiled judged)


-- | イベントの種類の名前。
kindOf :: DomainEvent -> String
kindOf event = unwords (showConstr (toConstr event) : gmapQ inner event)
    where
        inner :: Data d => d -> String
        inner = showConstr . toConstr
