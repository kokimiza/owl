-- | ファイルの中の封筒を開き、作り直す。
module Eyrie.Envelopes
    ( envelopesIn
    , fileOf
    , KeyRing (..)
    , keyRing
    , ringOf
    , Opened (..)
    , openOne
    , openBatch
    , resealed
    , fresh
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import Data.IORef
import GHC.Conc (par)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Digest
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
    DiscardsFile -> const ([], Nothing)
    IndexFile _ -> const ([], Nothing)
    BodiesFile _ -> const ([], Nothing)
    ValuesFile _ -> const ([], Nothing)
    PackFile _ -> readPack
    _ -> \bytes -> ([bytes], Nothing)


fileOf :: Path -> [ByteString] -> ByteString
fileOf = \case
    PackFile _ -> renderPack
    _ -> mconcat


-- | 封筒を開けるのに要るもの。
data KeyRing = KeyRing {
    unlocking :: RecordName -> KeyName -> IO (Either KeyFailure (Maybe RecordKey))
    , computable :: Methods
    }


-- | 一つの操作の間、同じ鍵を二度尋ねず、封筒ごとに計算し直さない。失敗は覚えない。
keyRing :: Application permission event state violation -> Custody -> IO KeyRing
keyRing app from = do
    asked <- newIORef Map.empty
    pure . (`KeyRing` methods (digests app)) $ \inRecord name ->
        readIORef asked >>= \known -> case Map.lookup (inRecord, name) known of
            Just key -> pure (Right key)
            Nothing ->
                findKey from name >>= traverse \found' -> do
                    let
                        key = readyIn inRecord <$> found'
                    key <$ modifyIORef' asked (Map.insert (inRecord, name) key)


ringOf :: Record s permission event state violation -> IO KeyRing
ringOf r = keyRing (application r) (custody r)


data Opened
    = Opened RecordKey (Commit Unverified)
    | -- | 壊れてはいない。鍵を持っていない
      Locked KeyName
    | Illegible Unreadable


openOne :: KeyRing -> RecordName -> ByteString -> IO (Either KeyFailure Opened)
openOne ring inRecord envelope = case readHeader envelope of
    Left reason -> shut (Illegible reason)
    Right header
        | headerRecord header /= inRecord -> shut (Illegible OtherRecord)
        | otherwise ->
            unlocking ring inRecord (headerKey header) >>= \case
                Left failure -> pure (Left failure)
                Right Nothing -> shut (Locked (headerKey header))
                Right (Just key) ->
                    pure (Right (openWith ring inRecord key envelope))
    where
        shut = pure . Right


openWith :: KeyRing -> RecordName -> RecordKey -> ByteString -> Opened
openWith ring record key = either Illegible (Opened key) . openCommit (computable ring) key record


{- | 同じ記録・同じ鍵の連続した封筒だけを先に開く。鍵は一操作中は同じものを使う（'keyRing'）。
見出しは並列化できる範囲を決めるだけで、認証・本文と値の照合は一件ずつ 'openCommit' で行う。
次の鍵の取得や利用側の判断は先取りしない。先読みする件数と暗号文の総量の両方を制限する。
-}
openBatch
    :: KeyRing
    -> RecordName
    -> ByteString
    -> [ByteString]
    -> IO (Either KeyFailure ([Opened], [ByteString]))
openBatch ring record first' more = fmap group <$> openOne ring record first'
    where
        group firstOpened@(Opened key _)
            | Just wanted <- nameOfKey record key =
                let
                    (batch, later) = collect wanted (15 :: Int) (256 * 1024) more
                    results = map (openWith ring record key) batch
                in
                    foldr par (firstOpened : results, later) results
        group other = ([other], more)
        collect wanted remaining budget rest@(bytes : later)
            | remaining > 0
            , BS.length bytes <= budget
            , Right header <- readHeader bytes
            , headerRecord header == record
            , headerKey header == wanted =
                let
                    (batch, after) = collect wanted (remaining - 1) (budget - BS.length bytes) later
                in
                    (bytes : batch, after)
            | otherwise = ([], rest)
        collect _ _ _ [] = ([], [])


{- | 当てはまる名前の封筒だけを開き、変えるものがあれば、元と同じ鍵で封をし直す。中身を確かめたコミットと、置き換える封筒を
返す。開けないものは、そのまま残す。
-}
resealed
    :: KeyRing
    -> RecordName
    -> (Name -> Bool)
    -> (Commit Unverified -> Maybe (Commit Unverified))
    -> ByteString
    -> IO (Maybe CommitId, ByteString)
resealed ring inRecord wanted change envelope
    | either (const False) (wanted . headerName) (readHeader envelope) =
        openOne ring inRecord envelope >>= \case
            Right (Opened key commit) -> case change commit of
                Nothing -> pure (Just (identityOf commit), envelope)
                Just changed ->
                    either (const (Nothing, envelope)) (Just (identityOf commit),)
                        . (\nonce -> sealCommit key nonce changed)
                        <$> fresh 24 mkNonce
            _ -> pure (Nothing, envelope)
    | otherwise = pure (Nothing, envelope)


-- | 暗号に使える乱数。長さが合うまで作り直す（合わないことはない）。
fresh :: Int -> (ByteString -> Maybe a) -> IO a
fresh size make = getRandomBytes size >>= maybe (fresh size make) pure . make
