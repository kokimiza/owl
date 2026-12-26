{- | Pack（設計書 9.17.4）：保存オブジェクトを、バイト列を変えずに一つのファイルへまとめたもの（@store/packs/\<id\>.owlpack@）。
帳簿を開くたびに全オブジェクトを読むので、ファイルの数がそのまま待ち時間になる（とくに Windows。12.4）。

@
"OWLPACK1\\n"                                9 バイト
\<件数\>                                      4 バイト（ビッグエンディアン）
[\<オブジェクトの ID 16 バイト\> \<長さ 4 バイト\>]  件数ぶん。ID の昇順で、重複しない
[\<オブジェクトのバイト列\>]                     件数ぶん。すき間なく並ぶ
@

* 物理的な置き場所だけを変える。オブジェクトの ID・署名・暗号文は変わらず、それぞれを単独で検証する。
* 索引は Pack 自身の先頭にだけ持つ。別のファイルにすると、食い違ったときの扱いが要る。
* 書いた Pack は変えない。値の抹消（9.15.3）は、新しい Pack を書いてから元の Pack を消す。
* 同じ ID のばらのファイル（@store/objects/@）があれば、そちらを採る。壊れた Pack の中のオブジェクトは、
  ばらのファイルを置くことで直せる。
-}
module Infrastructure.Store.Pack
    ( encodePack
    , decodePack
    , packCapacity
    , packPath
    , packFiles
    , packedIds
    , packedSizes
    , packedBytes
    , packLoose
    , largeObject
    , packLarge
    , rewritePacks
    )
where

import Control.Exception (IOException, try)
import Control.Monad (filterM, unless, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList, traverse_)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory, removeFile)
import System.FilePath (takeExtension, (</>))
import System.IO (IOMode (ReadMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Layout
    ( packsDir
    , readAllResults
    , readStrict
    , syncDirectory
    , writeDurably
    )
import Infrastructure.Store.Object (objectCandidates, objectFiles, objectPath)


-- * 形式（純粋）


magic :: ByteString
magic = "OWLPACK1\n"


-- | 件数の欄までの長さ。
prefixLength :: Int
prefixLength = BS.length magic + 4


entryLength :: Int
entryLength = 20


-- | オブジェクトを ID の順に並べて一つにまとめる。
encodePack :: NonEmpty (UUID, ByteString) -> LBS.ByteString
encodePack objects =
    Builder.toLazyByteString $
        Builder.byteString magic
            <> Builder.word32BE (fromIntegral (length sorted))
            <> foldMap
                ( \(i, b) -> Builder.lazyByteString (UUID.toByteString i) <> Builder.word32BE (fromIntegral (BS.length b))
                )
                sorted
            <> foldMap (Builder.byteString . snd) sorted
    where
        sorted = sortOn fst (foldr (:) [] objects)


{- | まとめたオブジェクトを取り出す。長さが一バイトでも合わない・ID が昇順でない（重複を含む）ものは読まない。
中身が正しいかは、取り出したオブジェクトごとに署名と認証タグで確かめる（呼び出し側）。
-}
decodePack :: ByteString -> Either String [(UUID, ByteString)]
decodePack bytes = do
    count <- decodePrefix bytes
    let
        (index, bodies) = BS.splitAt (prefixLength + count * entryLength) bytes
    entries <- decodeIndex count (BS.drop prefixLength index)
    unless (sum (map snd entries) == BS.length bodies) (Left "Pack の長さが索引と違う")
    pure (slices bodies entries)
    where
        slices _ [] = []
        slices rest ((i, n) : more) = let (body, after) = BS.splitAt n rest in (i, body) : slices after more


-- | 先頭（magic と件数）から件数を読む。
decodePrefix :: ByteString -> Either String Int
decodePrefix bytes = case BS.stripPrefix magic (BS.take prefixLength bytes) of
    Just count | BS.length count == 4, word32 count > 0 -> Right (word32 count)
    _ -> Left "Pack の先頭が不正"


decodeIndex :: Int -> ByteString -> Either String [(UUID, Int)]
decodeIndex count bytes
    | BS.length bytes /= count * entryLength = Left "Pack の索引が途中で切れている"
    | otherwise = do
        entries <- traverse entry [0 .. count - 1]
        let
            ids = map fst entries
        unless (and (zipWith (<) ids (drop 1 ids))) (Left "Pack の索引が ID の順でない")
        pure entries
    where
        entry n =
            let
                (i, size) = BS.splitAt 16 (BS.take entryLength (BS.drop (n * entryLength) bytes))
            in
                maybe (Left "Pack の索引が不正") (\u -> Right (u, word32 size)) (UUID.fromByteString (LBS.fromStrict i))


word32 :: ByteString -> Int
word32 = BS.foldl' (\n b -> shiftL n 8 .|. fromIntegral b) 0


-- * 置き場所


{- | 一つの Pack にまとめる件数。ばらのファイルは、この数になるまで残る。
多くすると Pack の数は減るが、ばらで残る数と、値の抹消で書き直す量が増える（10,000 件で Pack 約 40 個とばら 255 個以下）。
-}
packCapacity :: Int
packCapacity = 256


packPath :: FilePath -> UUID -> FilePath
packPath root pack = packsDir root </> (UUID.toString pack <> ".owlpack")


packFiles :: FilePath -> IO [FilePath]
packFiles root = do
    exists <- doesDirectoryExist (packsDir root)
    if exists
        then
            sort . map (packsDir root </>) . filter ((== ".owlpack") . takeExtension)
                <$> listDirectory (packsDir root)
        else pure []


-- | Pack の索引だけを読む：ID と、ファイルの中の位置・長さ。
readIndex :: FilePath -> IO (Map UUID (Int, Int))
readIndex file = withBinaryFile file ReadMode \h -> do
    count <- decoded . decodePrefix =<< BS.hGet h prefixLength
    entries <- decoded . decodeIndex count =<< BS.hGet h (count * entryLength)
    let
        starts = scanl (+) (prefixLength + count * entryLength) (map snd entries)
    pure (Map.fromDistinctAscList [(i, (start, size)) | ((i, size), start) <- zip entries starts])
    where
        decoded :: Either String a -> IO a
        decoded = either (ioError . userError . ((file <> "：") <>)) pure


-- | すべての Pack のオブジェクトの ID（中身は読まない）。
packedIds :: FilePath -> IO [UUID]
packedIds root = packFiles root >>= fmap concat . traverse (fmap Map.keys . readIndex)


-- | すべての Pack のオブジェクトの ID と大きさ（中身は読まない）。
packedSizes :: FilePath -> IO [(UUID, Int)]
packedSizes root = packFiles root >>= fmap concat . traverse (fmap (Map.toList . Map.map snd) . readIndex)


-- | Pack の中のオブジェクトのバイト列。その ID を持つ Pack がなければ 'Nothing'。
packedBytes :: FilePath -> UUID -> IO (Maybe ByteString)
packedBytes root objectId = packFiles root >>= search
    where
        search [] = pure Nothing
        search (file : rest) =
            (Map.lookup objectId <$> readIndex file) >>= \case
                Nothing -> search rest
                Just (start, size) -> withBinaryFile file ReadMode \h -> do
                    hSeek h AbsoluteSeek (fromIntegral start)
                    bytes <- BS.hGet h size
                    unless (BS.length bytes == size) (ioError (userError (file <> "：途中で切れている")))
                    pure (Just bytes)


-- * まとめる・書き直す（ロックの中で呼ぶ）


{- | ばらのオブジェクトが @capacity@ 個たまっていれば、古い順に @capacity@ 個ずつ Pack にまとめる。まとめたら真を返す。

Pack をディスクへ同期し、読み戻して元と同じことを確かめてから、ばらのファイルを消す。どこで止まっても、オブジェクトは
ばらのファイルか Pack のどちらか（または同じものが両方）にある。両方に残ったものは、次にまとめるときに、ばらの方を消す。
Pack と中身の違うばらのファイルは、利用者が直すために置いたものかもしれないので、まとめずに残す。
-}
packLoose :: Int -> FilePath -> IO Bool
packLoose capacity root = do
    -- 書込のたびに呼ぶので、足りない間は名前の一覧だけで済ませる
    candidates <- objectCandidates root
    if length candidates < capacity
        then pure False
        else do
            loose <- (\files -> sort [(i, f) | (Just i, f) <- files]) <$> objectFiles root
            packed <- Set.fromList <$> packedIds root
            let
                (again, fresh) = (filter ((`Set.member` packed) . fst) loose, filter ((`Set.notMember` packed) . fst) loose)
            for_ again \(objectId, file) -> do
                same <- (==) . Just <$> readStrict file <*> packedBytes root objectId
                when same (discard file)
            traverse_ (packGroup root) (groupsOf fresh)
            pure True
    where
        groupsOf objects = case splitAt capacity objects of
            (group, rest) | length group == capacity, Just some <- nonEmpty group -> some : groupsOf rest
            _ -> []


{- | 1 件で一つの Pack にするオブジェクトの大きさ（バイト。1 MiB）。確定報告書のほかの記録は、大きくても数十 KB
（設計書 12.4）。
-}
largeObject :: Integer
largeObject = 1024 * 1024


{- | @written@ のばらのオブジェクトのうち、@limit@ バイト以上のものを、たまるのを待たずに 1 件で一つの Pack にする。
まとめたら真を返す。大きいオブジェクトは解析に時間がかかり、写し（9.13.5）は Pack にしか作られないためである。

大きさを調べるのは、いま書いたものだけにする。ばらのファイルをすべて調べると、書込のたびに属性の問い合わせが要る。
途中で止まって残ったものは、'packLoose' がほかと一緒にまとめる。
-}
packLarge :: Integer -> FilePath -> [UUID] -> IO Bool
packLarge limit root written = do
    large <- filterM (isLarge . snd) [(objectId, objectPath root objectId) | objectId <- written]
    for_ large (packGroup root . pure)
    pure (not (null large))
    where
        isLarge file = do
            exists <- doesFileExist file
            if exists then (>= limit) <$> getFileSize file else pure False


-- | ばらのファイルを一つの Pack にまとめ、確かめてから元のファイルを消す。
packGroup :: FilePath -> NonEmpty (UUID, FilePath) -> IO ()
packGroup root group = do
    contents <- readAllResults (map snd (toList group)) >>= traverse (either ioError pure)
    for_ (nonEmpty (zip (map fst (toList group)) contents)) (writePack root)
    for_ group (discard . snd)


-- | 新しい Pack を書き、読み戻して確かめる。
writePack :: FilePath -> NonEmpty (UUID, ByteString) -> IO ()
writePack root objects = do
    Id pack <- generateId
    let
        file = packPath root pack
    writeDurably root False file (encodePack objects)
    written <- decodePack <$> readStrict file
    unless (written == Right (sortOn fst (foldr (:) [] objects))) $
        ioError (userError (file <> "：書いた Pack を読み戻せない"))


{- | 用済みのファイルを消す。消せなくても（Windows で他のプロセスが読んでいる間など）、同じものが二か所にあるだけで
害はないので、次の機会に任せる。
-}
discard :: FilePath -> IO ()
discard file = do
    _ <- try @IOException (removeFile file)
    pure ()


{- | @targets@ のどれかを含む Pack を、@change@ で中身を変えて書き直す（'Nothing' を返したオブジェクトは除く）。
新しい Pack を書いてから元の Pack を消す。元の Pack が消せなければ失敗する（消したはずの値が残るため）。
-}
rewritePacks :: FilePath -> [UUID] -> (UUID -> ByteString -> IO (Maybe ByteString)) -> IO ()
rewritePacks root targets change = do
    files <-
        packFiles root
            >>= filterM (fmap (not . Map.null . (`Map.restrictKeys` Set.fromList targets)) . readIndex)
    for_ files \file -> do
        objects <- readStrict file >>= either (ioError . userError . ((file <> "：") <>)) pure . decodePack
        changed <- for objects \(objectId, bytes) ->
            if objectId `elem` targets
                then fmap (objectId,) <$> change objectId bytes
                else pure (Just (objectId, bytes))
        for_ (nonEmpty (catMaybes changed)) (writePack root)
        removeFile file
        syncDirectory (packsDir root)
