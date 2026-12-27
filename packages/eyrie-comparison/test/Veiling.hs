-- | 抹消できる値を、中身の代わりに、記録と番号を示す目印へ替える（FR-EYR-030）。eyrie が規則に渡すのは、この形だけである。
module Veiling
    ( veil
    , veiledAlone
    , kindOf
    )
where

import Control.Monad (foldM)
import Data.Data (Data, gmapQ, showConstr, toConstr)
import Domain.Book
import Domain.Book.Step (Judged (..), Refusal (..))
import Domain.Event (DomainEvent)
import Eyrie (CommitId)
import Eyrie.Testing.Scenario (sampleId)
import Infrastructure.Codec (parseStored, toStored)
import Infrastructure.Codec.Redactable (replaceSlots)
import Test.QuickCheck

import Data.Text qualified as T
import Domain.Book.Step qualified as Owl

import Steps


veil :: CommitId -> [DomainEvent] -> Either String [DomainEvent]
veil name = traverse parseStored . replaceSlots (\n _ -> T.show name <> "/" <> T.show n) . map toStored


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
                (Owl.step (Owl.Standpoint name (const True)) veiled judged)


-- | イベントの種類の名前。
kindOf :: DomainEvent -> String
kindOf event = unwords (showConstr (toConstr event) : gmapQ inner event)
    where
        inner :: Data d => d -> String
        inner = showConstr . toConstr
