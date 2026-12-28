{- | 本文を、要るときにファイルから読む（設計書 6.5、NFR-EYR-001）。

履歴の本文は、記録の値に持たない。持つのは、採否の計算に要る足跡と、置き場所だけである。
-}
module Eyrie.Shelf
    ( Shelf
    , newShelf
    , shelfOf
    , badCopies
    , Misread (..)
    , Fetching
    , commitFrom
    , entriesFrom
    , valuesFrom
    )
where

import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.IORef
import Data.IntMap.Strict (IntMap)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Copy.Layout
import Eyrie.Document (Plain)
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
    , desk' :: Desk
    , recent :: IORef [Volume]
    , unusable' :: IORef (Set Name)
    }


data Volume = Volume {
    volumePath :: Path
    , volumeSize :: Int
    , inside :: Inside
    }


data Inside
    = Sealed (Map Name [ByteString])
    | Copied Bodies
    | Revealed (Map CommitId (IntMap Plain))
    | -- | ないか、読めない
      Nothing'


newShelf
    :: Application permission event state violation -> Custody -> Store -> RecordName -> Desk -> IO Shelf
newShelf app keys at name onDesk = do
    ring' <- keyRing app keys
    Shelf ring' at name onDesk <$> newIORef [] <*> newIORef Set.empty


shelfOf :: Record s permission event state violation -> IO Shelf
shelfOf r = newShelf (application r) (custody r) (store r) (label r) (desk r)


-- | 読めなかった写し。捨てて、次に作り直す。
badCopies :: Shelf -> IO (Set Name)
badCopies = readIORef . unusable'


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


-- | 持っていなければ、読む。
volume :: Shelf -> Path -> (ByteString -> Inside) -> ExceptT Misread IO Inside
volume shelf path open = do
    held <- lift (readIORef (recent shelf))
    case break ((== path) . volumePath) held of
        (before, one : later) -> inside one <$ lift (writeIORef (recent shelf) (one : before <> later))
        _ ->
            ExceptT (first NotFetched <$> notCallback (fetch (from shelf) path)) >>= \case
                Nothing -> pure Nothing'
                Just bytes -> do
                    let
                        !one = Volume path (BS.length bytes) $! open bytes
                    lift
                        (writeIORef (recent shelf) (one : within (mostBytes - volumeSize one) (take (mostFiles - 1) held)))
                    pure (inside one)
    where
        within left = \case
            one : rest | volumeSize one <= left -> one : within (left - volumeSize one) rest
            _ -> []


envelopesNamed :: Shelf -> Name -> Path -> ExceptT Misread IO [ByteString]
envelopesNamed shelf name path =
    volume shelf path indexed >>= \case
        Sealed byName -> pure (Map.findWithDefault [] name byName)
        _ -> pure []
    where
        indexed bytes =
            Sealed
                ( Map.fromListWith
                    (<>)
                    [(headerName header, [e]) | e <- fst (envelopesIn path bytes), Right header <- [readHeader e]]
                )


-- | 写しから読む。読めなければ、ないものとして、元のファイルから読む。
fromCopy
    :: FastCodec permission event -> Shelf -> CommitId -> Kept -> ExceptT Misread IO (Maybe (Entry event))
fromCopy codec shelf i k = case (deskKeyOf (desk' shelf), names) of
    (Just key, name : _) -> do
        bad <- lift (readIORef (unusable' shelf))
        inside' <-
            if Set.member name bad
                then pure Nothing'
                else volume shelf (BodiesFile name) (maybe Nothing' Copied . opened key name)
        -- 利用側の読み方が例外を投げても、元のファイルから読む
        read' <- case inside' of
            Copied bodies -> either (\CallbackFailed -> Nothing) id <$> lift (guarding (pure $! unpackEntry codec bodies i))
            _ -> pure Nothing
        read' <$ maybe (lift (modifyIORef' (unusable' shelf) (Set.insert name))) (const (pure ())) read'
    _ -> pure Nothing
    where
        names = [name | path <- Map.keys (copies k), Just name <- [Map.lookup path (copied (desk' shelf))]]
        opened key name bytes = openCopy ForCopyBodies key (inRecord shelf) name bytes >>= unpackBodies codec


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
        copy <- maybe (pure Nothing) (\codec -> fromCopy codec shelf i k) (copying app)
        maybe (reread k) pure copy
    where
        reread k =
            commitFrom shelf familiar i k (\commit -> understood (understand app i (bodyOf commit)) >>= entry)
                >>= maybe (throwE (Gone i)) pure


{- | 抹消できる値の中身。写しにあれば、復号せずに読む。写しは、置き換わったファイルの分だけが消えるので、写しがなければ、元の
ファイルから読む。
-}
valuesFrom :: Shelf -> Set Path -> CommitId -> Kept -> ExceptT Misread IO (IntMap Plain)
valuesFrom shelf familiar i k
    | IntSet.null expected = pure IntMap.empty
    | otherwise = copy >>= maybe reread pure
    where
        expected = IntSet.unions (Map.elems (copies k))
        whole values = values <$ guard (expected `IntSet.isSubsetOf` IntMap.keysSet values)
        reread = commitFrom shelf familiar i k (whole . plainsIn . bodyOf) >>= maybe scattered pure
        -- 同じコミットが二つのファイルにあり、別々の値が残っていることがある
        scattered =
            IntMap.mapMaybe id . IntMap.fromList <$> traverse one (IntSet.toAscList expected)
        one n = (n,) <$> commitFrom shelf familiar i k (IntMap.lookup n . plainsIn . bodyOf)
        copy = case (deskKeyOf (desk' shelf), names) of
            (Just key, name : _) ->
                volume shelf (ValuesFile name) (maybe Nothing' Revealed . opened key name) >>= \case
                    Revealed values -> pure (Map.lookup i values >>= whole)
                    _ -> pure Nothing
            _ -> pure Nothing
        names =
            [ name
            | path@(PackFile _) <- Map.keys (copies k)
            , Just name <- [Map.lookup path (copied (desk' shelf))]
            ]
        opened key name bytes = openCopy ForCopyValues key (inRecord shelf) name bytes >>= unpackValues
