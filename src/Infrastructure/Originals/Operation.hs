-- | 原本の操作に共通の失敗と、保存先の中の場所。
module Infrastructure.Originals.Operation
    ( OriginalError (..)
    , Operation
    , defaultDisk
    , storage
    , commit
    , locationsOf
    , safeRelativeLocator
    , locatedPath
    )
where

import Control.Monad.Except (ExceptT (..), withExceptT)
import Data.Text (Text)
import System.FilePath ((</>))

import Data.Text qualified as T

import Domain.Book.Context (findUsableLocations)
import Domain.Storage.Location (LocationId)
import Infrastructure.Lineage.OriginalErasure (OriginalErasureCodecError)
import Infrastructure.OpenBook.Session
import Infrastructure.Storage.Local

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data OriginalError
    = StorageProblem StorageError
    | CommitFailed Failure
    | KeyUnavailable
    | AlreadyRegistered E.EvidenceId
    | InvalidPeriod
    | OutputMismatch
    | NoLocation
    | ErasureSealProblem OriginalErasureCodecError
    | ErasureLocationUnavailable LocationId
    | -- | 保存先の設定（接続先・認証情報）が使えない
      BadStorageConfig
    deriving stock (Eq, Show)


type Operation = ExceptT OriginalError IO


defaultDisk :: OpenBook -> FilePath
defaultDisk b = openedRoot b </> "originals"


storage :: IO (Either StorageError a) -> Operation a
storage = withExceptT StorageProblem . ExceptT


commit :: IO (Either Failure a) -> Operation a
commit = withExceptT CommitFailed . ExceptT


locationsOf :: OpenBook -> E.Evidence -> [S.StorageLocation]
locationsOf b e = findUsableLocations (E.evidenceId e) (openedState b)


{- | 走査で見つけた所在として読んでよい相対パスか。絶対パス・上位への移動・
区切り文字の混入を弾く（hushway の候補の検査と同じ規則）。
-}
safeRelativeLocator :: Text -> Bool
safeRelativeLocator locator =
    not (T.null locator)
        && T.length locator <= 4096
        && not (T.isPrefixOf "/" locator)
        && not (T.any (\c -> c == '\\' || c == '\0') locator)
        && all (\part -> not (T.null part) && part /= "." && part /= "..") (T.splitOn "/" locator)


-- | 所在の相対パス（@/@ 区切り）を、この端末のパスにする。
locatedPath :: FilePath -> Text -> FilePath
locatedPath disk = foldl' (</>) disk . map T.unpack . T.splitOn "/"
