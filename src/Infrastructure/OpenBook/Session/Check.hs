-- | 帳簿の検査と、残ったロックの解除。
module Infrastructure.OpenBook.Session.Check
    ( BookCheck (..)
    , checkBook
    , unlockBook
    )
where

import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, CheckInputs (..), bookEvidence, emptyCheckInputs)
import Domain.Shared.Check (CheckResult, CheckStatus (..), Finding (..), mkCheckResult)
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

import Domain.Book qualified as Book
import Domain.Evidence qualified as E


-- | 帳簿の検査（@owl check@）の結果：正本の Tx の数・末端の数・照合の結果。
data BookCheck = BookCheck {
    checkedTxs :: Int
    , checkedTips :: Int
    , checkedReport :: LoadReport
    , checkedState :: BookState
    , checkedReviews :: [CheckResult]
    -- ^ 帳簿の内容の検証（7 章）。目録の照合（@CHK-INT-04@）は、読込の結果から決める
    , checkedOrphans :: Either StorageError [(E.EvidenceId, E.ArtifactId)]
    }
    deriving stock (Eq, Show)


-- | 正本をすべて読み込み、照合・線形化・再生する（9.6）。読めなければ 'StoreError'。
checkBook :: KeyStore -> UUID -> UTCTime -> FilePath -> IO (Either StoreError BookCheck)
checkBook keys peer now root =
    loadBookFull keys root peer >>= \case
        Left err -> pure (Left err)
        Right b -> do
            let
                state = storedState b
            files <- storageIO (orphans (root </> "originals") (bookEvidence state))
            pure . Right $
                BookCheck {
                    checkedTxs = Map.size (storedTxs b)
                    , checkedTips = length (storedTips b)
                    , checkedReport = storedReport b
                    , checkedState = state
                    , checkedReviews = Book.checkBook (inputsFrom (storedReport b)) state
                    , checkedOrphans = files
                    }
    where
        -- 原本のファイルは読まないので、その状態は渡さない（未検証として示す）
        inputsFrom report =
            emptyCheckInputs {
                externalChecks = [mkCheckResult "CHK-INT-04" Error [Finding [] | _ <- reportProblems report]]
                , checkedAt = Just now
                }


-- | 中断で残ったロックを解除する（@owl unlock --force@）。解除したロックの保持者を返す。
unlockBook :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlockBook = unlock
