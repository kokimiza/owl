module Application.Port.Storage.RegisterStorage (RegisterStorageRequest (..)) where

import Domain.Storage (StorageInput)


newtype RegisterStorageRequest = RegisterStorageRequest StorageInput
    deriving stock (Eq, Show)
