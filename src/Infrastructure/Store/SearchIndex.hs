-- | SQLite はメモリ内だけで開く。ファイルに書くのは認証付き暗号文だけ（9.13）。
module Infrastructure.Store.SearchIndex (IndexStatus (..), searchOriginals, rebuildIndex) where

import Control.Exception (bracket, bracketOnError, catch, mask_)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, toModifiedJulianDay)
import Database.SQLite3.Direct (Database (..))
import Foreign (Int64, Ptr, Word32, Word64, alloca, copyBytes, nullPtr, peek)
import Foreign.C.Types (CInt (..))
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (catchIOError, tryIOError)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID
import Database.SQLite3 qualified as SQL

import Domain.Book (bookEvidence)
import Domain.Shared.Digest (digestHex)
import Domain.Shared.Id (Id (..), parseId)
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Store.BookKey (currentDataKey)
import Infrastructure.Store.Layout (renameDurably)
import Query.EvidenceSearch

import Domain.Evidence qualified as E
import Infrastructure.Crypto qualified as Crypto


data IndexStatus = Rebuilt | CurrentIndex | Refreshed | Unavailable deriving stock (Eq, Show)


-- direct-sqlite には直列化 API のラッパーがない。同梱の SQLite と同じアロケータを使う。
foreign import ccall safe "sqlite3_serialize"
    serialize :: Ptr a -> Ptr () -> Ptr Int64 -> Word32 -> IO (Ptr b)


foreign import ccall safe "sqlite3_deserialize"
    deserialize :: Ptr a -> Ptr () -> Ptr b -> Int64 -> Int64 -> Word32 -> IO CInt


foreign import ccall unsafe "sqlite3_malloc64" allocate :: Word64 -> IO (Ptr a)


foreign import ccall unsafe "sqlite3_free" release :: Ptr a -> IO ()


snapshot :: Database -> IO ByteString
snapshot (Database db) = alloca \size -> bracket (serialize db nullPtr size 0) release \buf -> do
    when (buf == nullPtr) (fail "serialize")
    len <- peek size
    BS.packCStringLen (buf, fromIntegral len)


restore :: Database -> ByteString -> IO ()
restore (Database db) bytes = BS.useAsCStringLen bytes \(source, n) -> mask_ do
    buf <- allocate (fromIntegral n)
    when (buf == nullPtr) (fail "allocate")
    copyBytes buf source n
    -- FREEONCLOSE | RESIZEABLE。失敗時にも SQLite が解放する。
    rc <- deserialize db nullPtr buf (fromIntegral n) (fromIntegral n) 3
    unless (rc == 0) (fail "deserialize")


searchOriginals :: OpenBook -> Search -> IO (IndexStatus, [E.EvidenceId])
searchOriginals = runIndex False


rebuildIndex :: OpenBook -> IO IndexStatus
rebuildIndex b = fst <$> runIndex True b (Search Nothing Nothing Nothing Nothing Nothing)


runIndex :: Bool -> OpenBook -> Search -> IO (IndexStatus, [E.EvidenceId])
runIndex force b criteria = catchIOError (indexed `catch` \(_ :: SQL.SQLError) -> fallback) (const fallback)
    where
        state = openedState b
        fallback = pure (Unavailable, [E.evidenceId (original row) | row <- projectAll state, matches criteria row])
        dir = openedRoot b </> ".owl" </> "cache"
        path = dir </> "index.sqlite"
        aad = "owl/evidence-index/2"
        indexed = do
            (_, key) <- currentDataKey b >>= maybe (fail "key") pure
            cached <-
                if force
                    then pure Nothing
                    else do
                        file <- tryIOError (BS.readFile path)
                        pure do
                            bytes <- either (const Nothing) Just file
                            let
                                (nonce, sealed) = BS.splitAt 24 bytes
                            either (const Nothing) Just (Crypto.open key nonce aad sealed)
            SQL.withDatabase ":memory:" \db -> do
                SQL.exec db "PRAGMA temp_store=MEMORY"
                traverse_ (restore db) cached
                status <- refresh b db (isNothing cached)
                ids <- lookupIds db criteria
                when (status /= CurrentIndex) do
                    plain <- snapshot db
                    (nonce, sealed) <- Crypto.seal key aad plain >>= either fail pure
                    createDirectoryIfMissing True dir
                    let
                        cleanup (tmp, h) = hClose h >> removeFile tmp
                    bracketOnError (openBinaryTempFile dir "index.tmp") cleanup \(tmp, h) -> do
                        BS.hPut h (nonce <> sealed)
                        hClose h
                        renameDurably True tmp path
                pure (status, ids)


-- | 末端と反映済み Tx を照合する。履歴が取り除かれたら全件を作り直す。
refresh :: OpenBook -> Database -> Bool -> IO IndexStatus
refresh b db fresh = do
    when fresh $
        SQL.exec
            db
            "CREATE TABLE applied(digest TEXT PRIMARY KEY,tip INTEGER);CREATE TABLE evidence(id TEXT PRIMARY KEY,day TEXT,amount TEXT,party TEXT);CREATE INDEX dates ON evidence(day);CREATE INDEX amounts ON evidence(amount);"
    tips <- Set.fromList <$> column db "SELECT digest FROM applied WHERE tip=1" []
    if not fresh && tips == current
        then pure CurrentIndex
        else do
            applied <- Set.fromList <$> column db "SELECT digest FROM applied" []
            let
                reset = fresh || not (Set.isSubsetOf applied (Map.keysSet history))
                delta = if reset then history else Map.withoutKeys history applied
                affected = Set.unions (Map.elems delta)
                state = openedState b
            when reset $ SQL.exec db "DELETE FROM applied; DELETE FROM evidence"
            SQL.exec db "UPDATE applied SET tip=0 WHERE tip=1"
            batch
                db
                "INSERT OR REPLACE INTO applied VALUES (?,?)"
                [ [SQL.SQLText d, SQL.SQLInteger (if Set.member d current then 1 else 0)]
                | d <- Set.toList (Map.keysSet delta <> current)
                ]
            batch
                db
                "DELETE FROM evidence WHERE id=?"
                [[SQL.SQLText (UUID.toText i)] | Id i <- Set.toList affected]
            batch
                db
                "INSERT INTO evidence VALUES (?,?,?,?)"
                [ [ SQL.SQLText (UUID.toText i)
                  , optional dayValue (transactionDay row)
                  , optional orderedInteger (amount row)
                  , optional (SQL.SQLText . T.toCaseFold) (counterparty row)
                  ]
                | e@(Id i) <- Set.toList affected
                , Just row <- [E.findEvidence e (bookEvidence state) >>= projectEvidence state]
                ]
            pure (if reset then Rebuilt else Refreshed)
    where
        history = Map.fromList [(digestHex d, events) | (d, events) <- Map.elems (openedHistory b)]
        current = Set.fromList [digestHex d | i <- openedTips b, Just (d, _) <- [Map.lookup i (openedHistory b)]]


batch :: Database -> Text -> [[SQL.SQLData]] -> IO ()
batch db sql rows = SQL.withStatement db sql \stmt -> for_ rows \values -> do
    SQL.bind stmt values
    _ <- SQL.step stmt
    SQL.reset stmt


column :: Database -> Text -> [SQL.SQLData] -> IO [Text]
column db sql values = SQL.withStatement db sql \stmt -> do
    SQL.bind stmt values
    let
        collect acc =
            SQL.step stmt >>= \case
                SQL.Done -> pure (reverse acc)
                SQL.Row -> SQL.columnText stmt 0 >>= \value -> collect (value : acc)
    collect []


optional :: (a -> SQL.SQLData) -> Maybe a -> SQL.SQLData
optional = maybe SQL.SQLNull


dayValue :: Day -> SQL.SQLData
dayValue = orderedInteger . toModifiedJulianDay


-- | SQLite の整数幅に丸めず、符号・桁数・数字の順で比較する。負数は順序を反転。
orderedInteger :: Integer -> SQL.SQLData
orderedInteger n = SQL.SQLText (if n < 0 then "0" <> T.map invert digits else "1" <> digits)
    where
        decimal = T.show (abs n)
        digits = T.justifyRight 20 '0' (T.show (T.length decimal)) <> decimal
        invert c = toEnum (fromEnum '9' + fromEnum '0' - fromEnum c)


lookupIds :: Database -> Search -> IO [E.EvidenceId]
lookupIds db (Search start end low high name) = do
    let
        terms =
            [ (condition, v)
            | (condition, Just v) <-
                [ ("day>=?", dayValue <$> start)
                , ("day<=?", dayValue <$> end)
                , ("amount>=?", orderedInteger <$> low)
                , ("amount<=?", orderedInteger <$> high)
                , ("instr(party,?)>0", SQL.SQLText . T.toCaseFold <$> name)
                ]
            ]
        sql = "SELECT id FROM evidence WHERE " <> T.intercalate " AND " ("1" : map fst terms) <> " ORDER BY id"
    results <- column db sql (map snd terms)
    maybe (fail "invalid id") pure (traverse parseId results)
