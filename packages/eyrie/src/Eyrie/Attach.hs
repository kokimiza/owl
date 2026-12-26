{- | 付帯物を、中身を見ずに置く（FR-EYR-125）。

記録を開かなくても使える。鍵の封筒は、記録を復号する前に要るためである。
-}
module Eyrie.Attach
    ( attach
    , attachedTo
    , Attachments (..)
    )
where

import Control.Monad (join)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Format.Message
import Eyrie.Name
import Eyrie.Store


data Attachments = Attachments {
    attachedOnes :: Map Name Attachment
    , spoiledOnes :: Set Path
    -- ^ 中身が名前と合わない。ほかの端末から、もう一度受け取る
    }


-- | 上書きしない。同じものは、何度置いても一つである。壊れたものだけは、正しいもので置き換える。
attach :: Store -> [Attachment] -> IO (Either StoreFailure ())
attach at = \case
    [] -> pure (Right ())
    ones -> fmap join . exclusively at $ \w -> runExceptT do
        for_ [(AttachedFile name, renderAttachment one) | one <- ones, Just name <- [nameOfAttachment one]] \(path, bytes) ->
            ExceptT (createNew w path bytes) >>= \case
                Created -> pure ()
                MayVanish failure -> ExceptT (pure (Left failure))
                AlreadyThere -> do
                    there <- ExceptT (fetch at path)
                    if there == Just bytes then pure () else ExceptT (replace w path bytes)


attachedTo :: Store -> IO (Either StoreFailure Attachments)
attachedTo at = runExceptT do
    paths <- Set.toList . found <$> ExceptT (list at Attached)
    foldl' sorted (Attachments Map.empty Set.empty)
        <$> traverse (\p -> (p,) <$> ExceptT (fetch at p)) paths
    where
        sorted all' (path, bytes) = case bytes of
            Nothing -> all'
            Just there
                | Right one <- readAttachment there
                , Just name <- nameOfAttachment one
                , path == AttachedFile name ->
                    all' {attachedOnes = Map.insert name one (attachedOnes all')}
                | otherwise -> all' {spoiledOnes = Set.insert path (spoiledOnes all')}
