-- | 抹消できる値と、一つのコミットの中身を、ファイルから読む。どちらも、開いた記録には持たない。
module Eyrie.Value
    ( readValue
    , readEntry
    , Found (..)
    , ReadFailure (..)
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, throwE, withExceptT)
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Document
import Eyrie.Format.Commit
import Eyrie.Interpret
import Eyrie.Record
import Eyrie.Shelf


-- | 値がないことと、読めないことを区別する（FR-EYR-021）。
data Found
    = Present Plain
    | -- | 抹消の宣言がある。ファイルにまだ残っていても、渡さない
      Erased
    | -- | 宣言はないが、中身が届いていない
      NotArrived
    deriving stock (Eq, Show)


data ReadFailure
    = -- | その番号の値はない
      NoSuchValue
    | ValueUnread Misread
    deriving stock (Eq, Show)


readValue :: Record permission event state violation -> ValueRef -> IO (Either ReadFailure Found)
readValue r ref
    | Set.member ref (erasures r) = pure (Right Erased)
    | otherwise = runExceptT do
        k <- maybe (throwE NoSuchValue) pure (Map.lookup (valueIn ref) (kept r))
        if valueNumber ref < 0 || valueNumber ref >= valueCount k then throwE NoSuchValue else pure ()
        shelf <- lift (newShelf (custody r) (store r) (label r))
        maybe NotArrived Present
            <$> withExceptT ValueUnread (commitFrom shelf (Map.keysSet (files r)) (valueIn ref) k held)
    where
        held commit = listToMaybe (drop (valueNumber ref) (toList (bodyOf commit))) >>= fmap snd . contents


{- | 一つのコミットの、規則に渡した中身。統合と、知らない型を含むものと、この記録にないものには、ない。続けて多くを
読むなら 'Eyrie.Range.foldCommits' を使う。一つずつ読むと、同じファイルを何度も読む。
-}
readEntry
    :: Record permission event state violation -> CommitId -> IO (Either Misread (Maybe (Entry event)))
readEntry r i = case Map.lookup i (kept r) of
    Just k | strange k == Nothing -> runExceptT do
        shelf <- lift (newShelf (custody r) (store r) (label r))
        -- 統合は、読めても中身がない。読めなければ失敗にする
        commitFrom
            shelf
            (Map.keysSet (files r))
            i
            k
            (Just . understood . understand (application r) i . bodyOf)
            >>= maybe (throwE (Gone i)) (pure . (>>= entry))
    _ -> pure (Right Nothing)
