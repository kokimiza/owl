-- | 書込の排他（設計書 9.5.1・9.5.3）。
module Infrastructure.Store.Layout.Lock
    ( withLock
    , unlock
    , loadLock
    )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, try, tryJust)
import Control.Monad (guard, (<=<))
import Data.Aeson (object, (.:), (.=))
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , removeDirectoryRecursive
    )
import System.FilePath ((</>))
import System.IO.Error (isAlreadyExistsError)
import System.Process (getCurrentPid)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Lazy qualified as LBS

import Infrastructure.Store.Layout.Failure
import Infrastructure.Store.Layout.File
import Infrastructure.Store.Layout.Path


{- | @.owl/lock/@ を作って（ディレクトリの作成は原子的）保持者を書き、@action@ の後に必ず解除する。
他の書込（同期のプロセスの受信など）は短いので、既にあれば少し（最大 'lockPatience'）待ってから 'Locked' とする（9.5.1）。
-}
withLock :: FilePath -> UUID -> IO (Either StoreError a) -> IO (Either StoreError a)
withLock root peer action = do
    createDirectoryIfMissing True (localDir root)
    acquired <- acquire lockPatience
    case acquired of
        Left () -> Left . Locked lock <$> lockOwner root
        Right () ->
            ( do
                pid <- getCurrentPid
                now <- getCurrentTime
                LBS.writeFile
                    (lock </> ownerFile)
                    (Aeson.encode (ownerValue (LockOwner (fromIntegral pid) peer now)))
                action
            )
                `finally` removeDirectoryRecursive lock
    where
        lock = lockDir root
        acquire retries = do
            attempt <- tryJust (guard . isAlreadyExistsError) (createDirectory lock)
            case attempt of
                Left () | retries > 0 -> threadDelay lockPoll *> acquire (retries - 1 :: Int)
                _ -> pure attempt


-- | ロックが解けるのを待つ回数と間隔（合わせて 5 秒。9.5.1）。
lockPatience :: Int
lockPatience = 100


lockPoll :: Int
lockPoll = 50_000


{- | 中断で残ったロックを利用者の指示で解除する（9.5.3、@owl unlock --force@）。解除したロックの保持者を返す。
ロックがなければ何もしない。
-}
unlock :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlock root = guarded do
    exists <- doesDirectoryExist (lockDir root)
    if not exists
        then pure (Right Nothing)
        else do
            owner <- lockOwner root
            removeDirectoryRecursive (lockDir root)
            pure (Right owner)


{- | 残っているロック（9.5.3、@owl doctor@）：なければ 'Nothing'、あれば保持者（読めなければ 'Nothing'）。
変更はしない。
-}
loadLock :: FilePath -> IO (Maybe (Maybe LockOwner))
loadLock root = do
    exists <- doesDirectoryExist (lockDir root)
    if exists then Just <$> lockOwner root else pure Nothing


lockOwner :: FilePath -> IO (Maybe LockOwner)
lockOwner root = do
    bytes <- try @IOException (readStrict (lockDir root </> ownerFile))
    pure (either (const Nothing) (Aeson.parseMaybe ownerParser <=< Aeson.decodeStrict) bytes)
    where
        ownerParser = Aeson.withObject "owner" \o -> LockOwner <$> o .: "pid" <*> o .: "peer" <*> o .: "since"


ownerFile :: FilePath
ownerFile = "owner.json"


ownerValue :: LockOwner -> Aeson.Value
ownerValue o = object ["pid" .= ownerProcess o, "peer" .= ownerPeer o, "since" .= ownerSince o]
