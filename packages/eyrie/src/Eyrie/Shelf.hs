{- | 本文を、要るときにファイルから読む（設計書 6.5、NFR-EYR-001）。

履歴の本文は、記録の値に持たない。持つのは、採否の計算に要る足跡と、置き場所だけである。
-}
module Eyrie.Shelf
    ( Shelf
    , newShelf
    , Misread (..)
    , Fetching
    , commitFrom
    , entriesFrom
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.IORef
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


-- | 直前に読んだファイルを、少しだけ持っておく。一つの操作の間だけ使う。その後に、ファイルが書き直されうるからである。
data Shelf = Shelf {
    ring :: KeyRing
    , from :: Store
    , inRecord :: RecordName
    , recent :: IORef [Volume]
    }


data Volume = Volume {
    volumePath :: Path
    , volumeSize :: Int
    , byName :: Map Name [ByteString]
    }


newShelf :: Custody -> Store -> RecordName -> IO Shelf
newShelf keys at name = do
    ring' <- keyRing keys
    Shelf ring' at name <$> newIORef []


-- | 確かめ終えたはずの本文を、読み直せない。
data Misread
    = NotFetched StoreFailure
    | NotUnlocked KeyFailure
    | -- | 置いてあった所に、もうない。壊れたか、消えたか、鍵をなくした
      Gone CommitId
    deriving stock (Eq, Show)


type Fetching event = CommitId -> ExceptT Misread IO (Entry event)


{- | 長く分かれた分岐では、同じファイルを行き来するので、いくつか持っておく。まとめたファイルは 16 MiB まであるので、合わせた
大きさにも上限を設ける。
-}
mostFiles, mostBytes :: Int
mostFiles = 8
mostBytes = 32 * 1024 * 1024


envelopesNamed :: Shelf -> Name -> Path -> ExceptT Misread IO [ByteString]
envelopesNamed shelf name path = do
    held <- lift (readIORef (recent shelf))
    case break ((== path) . volumePath) held of
        (_, one : _) -> pure (named' one)
        _ ->
            ExceptT (first NotFetched <$> notCallback (fetch (from shelf) path)) >>= \case
                Nothing -> pure []
                Just bytes -> do
                    let
                        one = Volume path (BS.length bytes) (indexed bytes)
                    lift
                        (writeIORef (recent shelf) (one : within (mostBytes - volumeSize one) (take (mostFiles - 1) held)))
                    pure (named' one)
    where
        named' = Map.findWithDefault [] name . byName
        indexed bytes =
            Map.fromListWith
                (<>)
                [(headerName header, [e]) | e <- fst (envelopesIn path bytes), Right header <- [readHeader e]]
        within left = \case
            one : rest | volumeSize one <= left -> one : within (left - volumeSize one) rest
            _ -> []


{- | コミットを探して、求めるものを取り出す。開いた後にほかの書き手がまとめていれば、知らないファイルに移っているので、
見つからなければ、知らないファイルも探す。
-}
commitFrom
    :: Shelf
    -> Set Path
    -- ^ 知っているファイル
    -> CommitId
    -> Kept
    -> (Commit Unverified -> Maybe a)
    -> ExceptT Misread IO (Maybe a)
commitFrom shelf familiar i k wanted = search (Map.keys (copies k)) >>= maybe (strangers >>= search) (pure . Just)
    where
        search = \case
            [] -> pure Nothing
            path : rest -> envelopesNamed shelf (named k) path >>= among >>= maybe (search rest) (pure . Just)
        among = \case
            [] -> pure Nothing
            e : rest ->
                ExceptT (first NotUnlocked <$> notCallback (openOne (ring shelf) (inRecord shelf) e)) >>= \case
                    Opened _ commit | identityOf commit == i, Just a <- wanted commit -> pure (Just a)
                    _ -> among rest
        strangers = do
            listed <-
                traverse
                    (fmap found . ExceptT . fmap (first NotFetched) . notCallback . list (from shelf))
                    [Commits, Packs]
            pure (Set.toList (Set.unions listed `Set.difference` familiar))


-- | 手元にあるものは、読まずに渡す。知らない型を含むものは、分かる所だけを渡す。
entriesFrom
    :: Application permission event state violation
    -> Shelf
    -> Set Path
    -> Map CommitId Kept
    -> Map CommitId (Entry event)
    -> Fetching event
entriesFrom app shelf familiar known inHand i = case Map.lookup i inHand of
    Just e -> pure e
    Nothing -> do
        k <- maybe (throwE (Gone i)) pure (Map.lookup i known)
        commitFrom shelf familiar i k (\commit -> understood (understand app i (bodyOf commit)) >>= entry)
            >>= maybe (throwE (Gone i)) pure
