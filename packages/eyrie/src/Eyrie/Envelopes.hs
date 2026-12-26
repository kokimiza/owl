-- | ファイルの中の封筒を開き、作り直す。
module Eyrie.Envelopes
    ( envelopesIn
    , fileOf
    , KeyRing
    , keyRing
    , Opened (..)
    , openOne
    , fresh
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import Data.IORef

import Data.Map.Strict qualified as Map

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Failure
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Format.Pack
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


-- | 途中で読めなくなったら、読めた所までと、その理由。
envelopesIn :: Path -> ByteString -> ([ByteString], Maybe Unreadable)
envelopesIn = \case
    Label -> const ([], Nothing)
    CommitFile _ -> \bytes -> ([bytes], Nothing)
    PackFile _ -> readPack


fileOf :: Path -> [ByteString] -> ByteString
fileOf = \case
    PackFile _ -> renderPack
    _ -> mconcat


type KeyRing = KeyName -> IO (Either KeyFailure (Maybe RecordKey))


-- | 一つの操作の間、同じ鍵を二度尋ねない。失敗は覚えない。
keyRing :: Custody -> IO KeyRing
keyRing from = do
    asked <- newIORef Map.empty
    pure \name ->
        readIORef asked >>= \known -> case Map.lookup name known of
            Just key -> pure (Right key)
            Nothing -> findKey from name >>= traverse (\key -> key <$ modifyIORef' asked (Map.insert name key))


data Opened
    = Opened RecordKey (Commit Unverified)
    | Shut Trouble


openOne :: KeyRing -> RecordName -> Path -> ByteString -> IO (Either KeyFailure Opened)
openOne ring inRecord path envelope = case readHeader envelope of
    Left reason -> shut (Unreadable path reason)
    Right header
        | headerRecord header /= inRecord -> shut (Unreadable path OtherRecord)
        | otherwise ->
            ring (headerKey header) >>= \case
                Left failure -> pure (Left failure)
                Right Nothing -> shut (NoKey path (headerKey header))
                Right (Just key) ->
                    pure
                        (Right (either (Shut . Unreadable path) (Opened key) (openCommit methods key inRecord envelope)))
    where
        shut = pure . Right . Shut


-- | 暗号に使える乱数。長さが合うまで作り直す（合わないことはない）。
fresh :: Int -> (ByteString -> Maybe a) -> IO a
fresh size make = getRandomBytes size >>= maybe (fresh size make) pure . make
