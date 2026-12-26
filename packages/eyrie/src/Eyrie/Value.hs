-- | 抹消できる値を読む。状態には入らないので、要るときにファイルから読む。
module Eyrie.Value
    ( readValue
    , Found (..)
    , ReadFailure (..)
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Maybe (catMaybes, listToMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Document
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Record
import Eyrie.Store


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
    | ValueUnread StoreFailure
    | ValueLocked KeyFailure
    deriving stock (Eq, Show)


readValue :: Record permission event state violation -> ValueRef -> IO (Either ReadFailure Found)
readValue r ref
    | Set.member ref (erasures r) = pure (Right Erased)
    | otherwise = runExceptT do
        k <- maybe (throwE NoSuchValue) pure (Map.lookup (valueIn ref) (kept r))
        if valueNumber ref < 0 || valueNumber ref >= valueCount k then throwE NoSuchValue else pure ()
        ring <- lift (keyRing (custody r))
        here <- within ring k (Map.keys (copies k))
        -- 開いた後にほかの書き手がまとめていれば、知らないファイルに移っている
        maybe (maybe NotArrived Present <$> (strangers >>= within ring k)) (pure . Present) here
    where
        strangers = do
            listed <-
                traverse (fmap found . ExceptT . fmap (first ValueUnread) . list (store r)) [Commits, Packs]
            pure (Set.toList (Set.unions listed `Set.difference` Map.keysSet (files r)))
        within ring k paths = listToMaybe . concat <$> traverse (inFile ring k) paths
        inFile ring k path = do
            bytes <- ExceptT (first ValueUnread <$> fetch (store r) path)
            let
                mine =
                    [ envelope
                    | envelope <- foldMap (fst . envelopesIn path) bytes
                    , Right header <- [readHeader envelope]
                    , headerName header == named k
                    ]
            opened <- traverse (ExceptT . fmap (first ValueLocked) . openOne ring (label r) path) mine
            pure
                ( catMaybes
                    [ snd <$> contents value
                    | Opened _ commit <- opened
                    , identityOf commit == valueIn ref
                    , value <- take 1 (drop (valueNumber ref) (toList (bodyOf commit)))
                    ]
                )
