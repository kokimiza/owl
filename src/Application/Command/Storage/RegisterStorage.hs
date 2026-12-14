module Application.Command.Storage.RegisterStorage (registerStorage) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Storage.RegisterStorage
import Domain.Book (BookCommand (..), BookState)

import Domain.Storage qualified as S


registerStorage
    :: CommandEnv -> BookState -> RegisterStorageRequest -> Either AppError (Committed S.StorageId)
registerStorage env state (RegisterStorageRequest input) =
    fmap (key <$) (commitCommands env state (WriteStorage (S.RegisterStorage key input) :| []))
    where
        key = freshId 1 env
