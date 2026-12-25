-- | 帳簿の検査と、残ったロックの解除。
module Infrastructure.OpenBook.Session.Check
    ( BookCheck (..)
    , checkBook
    , unlockBook
    )
where

import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map

import Domain.Book (bookEvidence)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Storage.Local (StorageError (..), orphans, storageIO)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , LockOwner (..)
    , StoreError (..)
    , StoredBook (..)
    , loadBookFull
    , storedTips
    , unlock
    )

import Domain.Evidence qualified as E


-- | 帳簿の検査（@owl check@）の結果：正本の Tx の数・末端の数・照合の結果。
data BookCheck = BookCheck {
    checkedTxs :: Int
    , checkedTips :: Int
    , checkedReport :: LoadReport
    , checkedOrphans :: Either StorageError [(E.EvidenceId, E.ArtifactId)]
    }
    deriving stock (Eq, Show)


-- | 正本をすべて読み込み、照合・線形化・再生する（9.6）。読めなければ 'StoreError'。
checkBook :: KeyStore -> UUID -> FilePath -> IO (Either StoreError BookCheck)
checkBook keys peer root =
    loadBookFull keys root peer >>= \case
        Left err -> pure (Left err)
        Right b -> do
            files <- storageIO (orphans (root </> "originals") (bookEvidence (storedState b)))
            pure (Right (BookCheck (Map.size (storedTxs b)) (length (storedTips b)) (storedReport b) files))


-- | 中断で残ったロックを解除する（@owl unlock --force@）。解除したロックの保持者を返す。
unlockBook :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlockBook = unlock
