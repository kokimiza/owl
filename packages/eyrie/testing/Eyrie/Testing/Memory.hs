-- | メモリの上だけの保存先。
module Eyrie.Testing.Memory (memoryStore) where

import Data.Foldable (traverse_)
import Data.IORef

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Store


-- | 失敗も障害も起きない。それらを試すときは、'Eyrie.Testing.Disk' を使う。
memoryStore :: IO Store
memoryStore = do
    files' <- newIORef Map.empty
    pure
        Store {
            fetch = \path -> Right . Map.lookup path <$> readIORef files'
            , list = \folder -> do
                there <- Map.keysSet <$> readIORef files'
                pure (Right (Listing (Set.filter ((== folder) . fst . pathWithin) there) [] False))
            , exclusively = \act ->
                Right
                    <$> act
                        Writer {
                            createNew = \path bytes -> do
                                there <- readIORef files'
                                if Map.member path there
                                    then pure (Right AlreadyThere)
                                    else Right Created <$ writeIORef files' (Map.insert path bytes there)
                            , replace = \path bytes ->
                                Right <$> modifyIORef' files' (Map.insert path bytes . forgetting path)
                            , jot = \path bytes -> Right <$> modifyIORef' files' (Map.insert path bytes)
                            , remove = \paths ->
                                Right <$> traverse_ (\path -> modifyIORef' files' (Map.delete path . forgetting path)) paths
                            }
            }
    where
        forgetting path there = foldl' (flip Map.delete) there (copiesOf path)
