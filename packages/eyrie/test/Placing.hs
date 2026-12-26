-- | eyrie の公開 API を通らずに、正しい形のコミットを作り、置く。
module Placing
    ( following
    , numbered
    , joining
    , sealing
    , sealingAs
    , recast
    , placing
    , pathOf
    , nameFor
    , unheard
    )
where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Digest
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Name
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, nameOf, nonceOf, saltOf)
import Passbooks


pathOf :: Name -> FilePath
pathOf name = "book/commits/" <> T.unpack (toHex (nameBytes name))


nameFor :: Disk -> CommitId -> Name
nameFor disk h =
    expected
        "名前"
        (foldr (\c _ -> Just (bodyName (bodyOf c))) Nothing [c | c <- stored disk, identityOf c == h])


-- | 根が登録した主体が書いた、一つのイベント。
following :: Disk -> CommitId -> CommitId -> Int -> Typed Plain -> Body (Salt, Plain)
following disk enrolling parent who act =
    Body
        bookName
        (nameOf 66)
        sha256Commit
        ( EventsBody
            ((enrolling, nameFor disk enrolling), who)
            (parent, nameFor disk parent)
            (fmap (saltOf 1,) act :| [])
            Null
        )


-- | これらを親とする統合。
joining :: Disk -> Set CommitId -> Body (Salt, Plain)
joining disk parents = mergeOf secret' bookName (expected "親" (several names))
    where
        commits = stored disk
        secret' =
            expected
                "根の秘密"
                (foldr const Nothing [Just s | c <- commits, RootBody s _ _ _ <- [bodyContent (bodyOf c)]])
        names =
            Map.fromList [(identityOf c, bodyName (bodyOf c)) | c <- commits, Set.member (identityOf c) parents]


numbered :: Int -> Body r -> Body r
numbered n body = body {bodyName = nameOf n}


-- | 利用側の関数が知らない型。
unheard :: Typed Plain
unheard = (noting "先の版の中身") {typeName = "tomorrow"}


-- | この鍵で署名して（統合なら署名せずに）封をする。
sealing :: ByteString -> Body (Salt, Plain) -> IO (CommitId, ByteString)
sealing = sealingAs "sample/1"


-- | 署名の方式の名前を変えられる。
sealingAs :: Text -> ByteString -> Body (Salt, Plain) -> IO (CommitId, ByteString)
sealingAs scheme by body = do
    unsigned <- either (fail . show) pure (prepare standardMethods body)
    signature <- case bodyContent body of
        MergeBody _ -> pure Nothing
        _ -> do
            signed <- sign (signerFor by) (messageOf scheme (preparedIdentity unsigned))
            either (fail . show) (pure . Just . Signature scheme) signed
    commit <- maybe (fail "署名の有無が合わない") pure (close signature unsigned)
    bytes <-
        either (fail . show) pure (sealCommit (expected "鍵" (sampleRecordKey 1)) (nonceOf 1) commit)
    pure (preparedIdentity unsigned, bytes)


-- | 同じコミットを、変えてから封をし直す。
recast :: Int -> (Commit Unverified -> Commit Unverified) -> ByteString -> IO ByteString
recast n change bytes = do
    commit <- either (fail . show) pure (openCommit standardMethods theKey bookName bytes)
    either (fail . show) pure (sealCommit theKey (nonceOf n) (change commit))
    where
        theKey = expected "鍵" (sampleRecordKey 1)


-- | ファイルを置いて、開く。
placing :: ByteString -> Body (Salt, Plain) -> Disk -> IO (Passbook, Disk)
placing by body disk = do
    (_, bytes) <- sealing by body
    (opened, later) <- onDisk (putFile (pathOf (bodyName body)) bytes disk) (openingWith custodian)
    either (fail . show) (pure . (,later) . result) opened
