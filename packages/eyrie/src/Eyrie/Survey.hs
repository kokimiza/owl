-- | 記録のファイルをすべて読み、開けたコミットと、開けなかった理由に分ける。
module Eyrie.Survey
    ( Survey (..)
    , survey
    , labelBytes
    , needOf
    , Opening
    , OpenFailure (..)
    )
where

import Control.Monad (guard, (<$!>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.IORef
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Copy
import Eyrie.Copy.Layout
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Document.Canonical
import Eyrie.Envelopes
import Eyrie.Failure
import Eyrie.Format.Commit
import Eyrie.Format.Discards
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.History (Defect)
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Record
import Eyrie.Sharing
import Eyrie.Shelf
import Eyrie.Sketch
import Eyrie.Store


data OpenFailure
    = -- | 記録がない
      NothingThere
    | StoreFailed StoreFailure
    | -- | 鍵の置き場を読めない。破損ではない
      KeysFailed KeyFailure
    | -- | この版の eyrie が知らない形式
      TooNew Unreadable
    | -- | 記録の名前が、一つに決まらない
      Unlabelled
    | -- | 根を読めない。理由
      RootMissing [Trouble]
    | SeveralRoots (Set CommitId)
    | RootRefused Defect
    | -- | ほかの書き手がまとめ続けていて、読み終えられない
      KeepsMoving
    | CallbackThrew
    | -- | 確かめた後に読み直した本文が、なくなっていた
      Unreread Misread
    deriving stock (Eq, Show)


type Opening = ExceptT OpenFailure IO


data Survey permission event = Survey {
    surveyed :: RecordName
    , labelled :: Bool
    , otherFiles :: [Place]
    , commits :: Map CommitId (Sketch permission event)
    , interrupted :: Bool
    -- ^ 前の書き手が、途中で止まった跡がある
    , closed :: [Trouble]
    , sizes :: Map Path Int
    , undecided :: Map Path Held
    -- ^ 足りない親は、直接の親のすべて。手元にあるものは、まだ除いていない
    , letGo :: Maybe Discards
    -- ^ 一覧があるのに読めなければ、ない
    , copyist :: Maybe (Copyist permission event)
    -- ^ 写しを使わない深さなら、ない
    , fromCopies :: Map Path Name
    -- ^ 写しから読んだファイルと、その写し
    , uncopied :: Map Path Cover
    , idleCopies :: Set Path
    -- ^ もう使わない写し
    }


-- | 一つのファイルから読んだもの。
data Filed permission event = Filed {
    filedSize :: !Int
    , filedCommits :: !(Map CommitId (Sketch permission event))
    , filedFailures :: ![Trouble]
    , filedFrom :: !Origin
    }


data Origin
    = OfCopy !Name
    | -- | 復号した。写しを作るなら、そのときに比べるハッシュ
      Decrypted !(Maybe Cover)


{- | すべてのファイルを読む。排他は取らない。まとめる作業は、まとめたファイルを作ってから元を消すので、元の一覧を先に取れば、
消えていたときに一覧を取り直すだけで、漏れなく読める。
-}
survey
    :: Ord permission
    => Application permission event state violation
    -> KeyRing
    -> Store
    -> Depth
    -> Maybe DeviceKey
    -> Opening (Survey permission event)
survey app ring at depth onDevice = lift (newIORef nothingSeen) >>= \seen -> surveying seen app ring at depth onDevice


surveying
    :: Ord permission
    => IORef Seen
    -> Application permission event state violation
    -> KeyRing
    -> Store
    -> Depth
    -> Maybe DeviceKey
    -> Opening (Survey permission event)
surveying seen app ring at depth onDevice = go (5 :: Int)
    where
        go left = do
            top <- listing Top
            loose <- listing Commits
            packed <- listing Packs
            later <- listing Waiting
            turned <- listing Refused
            -- 全検査は端末の写しの置き場を一覧できなくても行える。
            other <- traverse listing ([Witnesses, Attached] <> [Local | depth /= Whole])
            let
                paths = Set.toAscList (found loose <> found packed)
            if null paths then throwE NothingThere else pure ()
            stored <- get Label >>= maybe (pure Nothing) readLabelFile
            name <- maybe (guess paths) pure stored
            let
                copying' = guard (depth /= Whole) *> onDevice >>= \key -> copyistFor app key at name
            -- 写しを読めないことは、開けない理由にしない
            shelved <-
                maybe (pure nothingShelved) (fmap (either (const nothingShelved) id) . lift . readCopies) copying'
            reading <- traverse (oneFrom copying' (candidates shelved) name) paths
            case sequenceA reading of
                Nothing
                    | left > 0 -> go (left - 1)
                    | otherwise -> throwE KeepsMoving
                Just files' -> do
                    pending <-
                        traverse (\p -> (p,) <$> (get p >>= traverse (undecidedIn name))) (Set.toList (found later))
                    -- 捨てる側は、一覧を書いてからファイルを消す。最後に読めば、消えたものは必ず一覧にある
                    gone <- get DiscardsFile >>= maybe (pure (Just noDiscards)) (discardsIn name)
                    let
                        used = Map.fromList [(p, copy) | (p, Filed {filedFrom = OfCopy copy}) <- zip paths files']
                    pure
                        Survey {
                            surveyed = name
                            , labelled = stored /= Nothing
                            , otherFiles = foldMap strays (top : loose : packed : later : turned : other)
                            , interrupted = unfinished top
                            , commits = Map.unionsWith together [filedCommits f | f <- files']
                            , closed = foldMap filedFailures files'
                            , sizes = Map.fromList (zip paths (map filedSize files'))
                            , undecided = Map.fromList [(p, h) | (p, Just h) <- pending]
                            , letGo = gone
                            , copyist = copying'
                            , fromCopies = used
                            , uncopied = Map.fromList [(p, c) | (p, Filed {filedFrom = Decrypted (Just c)}) <- zip paths files']
                            , idleCopies =
                                Set.union
                                    (unreadable shelved)
                                    ( foldMap
                                        filesOfCopy
                                        ( Set.difference
                                            (Set.fromList (map inCopy (concat (Map.elems (candidates shelved)))))
                                            (Set.fromList (Map.elems used))
                                        )
                                    )
                            }
        listing = ExceptT . fmap (first StoreFailed) . list at
        get = ExceptT . fmap (first StoreFailed) . fetch at

        nothingShelved = Shelved Map.empty Set.empty

        -- なくなっていれば、ない
        oneFrom copying' shelved name path
            | depth == Listed, PackFile _ <- path, c : _ <- here = pure (Just (copiedAs c))
            | otherwise =
                get path >>= traverse \bytes -> do
                    let
                        hash = sourceHash bytes
                    case matching hash here of
                        Just c -> pure (copiedAs c)
                        Nothing -> one name path bytes ((\_ -> Cover (BS.length bytes) hash) <$!> copying')
            where
                here = Map.findWithDefault [] path shelved
        copiedAs c = Filed (coveredSize (cover c)) (sketches c) [] (OfCopy (inCopy c))

        discardsIn name bytes = case readHeader bytes of
            Left _ -> pure Nothing
            Right header -> do
                key <- ExceptT (first KeysFailed <$> unlocking ring name (headerKey header))
                pure (key >>= \k -> either (const Nothing) Just (openDiscards (computable ring) k name bytes))

        undecidedIn name bytes = do
            opened <- ExceptT (first KeysFailed <$> openOne ring name bytes)
            pure (uncurry Held (needOf opened) (BS.length bytes))

        one name path bytes cover' = do
            let
                (envelopes, cut) = envelopesIn path bytes
            (failed, found') <- partitionEithers <$> drawAll name path envelopes
            let
                !drawn = Map.fromListWith together found'
                !failures = failed <> foldMap (pure . Unreadable path) cut
                !size = BS.length bytes
            pure (Filed size drawn failures (Decrypted cover'))

        state' act = do
            (!a, !next) <- act <$> readIORef seen
            a <$ writeIORef seen next

        -- 順序に依存する共有と失敗の処理は元の順に行い、一組ごとに本文を手放す。
        drawAll _ _ [] = pure []
        drawAll name path (first' : more) = do
            (batch, rest) <- ExceptT (first KeysFailed <$> openBatch ring name first' more)
            here <- traverse (drawnFrom path) batch
            (here <>) <$> drawAll name path rest

        drawnFrom path = \case
            Opened _ c -> do
                drawn <-
                    ExceptT
                        ( first (\CallbackFailed -> CallbackThrew)
                            <$> guarding (pure $! sketch app (Map.singleton path (valuesHeld (bodyOf c))) c)
                        )
                shared <- lift (state' (`sharing` drawn))
                let
                    !i = maybe (identityOf c) identity (outlined shared)
                pure (Right (i, shared))
            Locked key -> pure (Left (NoKey path key))
            Illegible !reason -> pure (Left (Unreadable path reason))

        -- 識別を失っていたら、封筒の見出しから決める（設計書 4.6）
        guess paths = do
            headers <- traverse (\p -> foldMap (fst . envelopesIn p) <$> get p) paths
            case Set.toList (Set.fromList [headerRecord h | Right h <- readHeader <$> concat headers]) of
                [only] -> pure only
                _ -> throwE Unlabelled


needOf :: Opened -> (Maybe CommitId, Need)
needOf = \case
    Opened _ commit -> (Just (identityOf commit), Parents (parentsIn (bodyOf commit)))
    Locked name -> (Nothing, Key name)
    Illegible _ -> (Nothing, Upgrade)


labelFormat :: Text
labelFormat = "eyrie/1"


labelBytes :: RecordName -> ByteString
labelBytes name =
    renderPlain
        (object [("format", Written labelFormat), ("record", Written (toHex (recordNameBytes name)))])


-- | 壊れていれば、ないものとして扱う。知らない版なら、開かない。
readLabelFile :: ByteString -> Opening (Maybe RecordName)
readLabelFile bytes = case readPlain bytes >>= record ((,) <$> field "format" aText <*> field "record" theDocument) of
    Left _ -> pure Nothing
    Right (format, name)
        | format /= labelFormat -> throwE (TooNew (Newer (RecordFormat format)))
        | otherwise -> pure (either (const Nothing) Just (bytesOf recordName name))
