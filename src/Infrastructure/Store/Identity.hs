{- | 帳簿の識別 @owl.toml@（設計書 9.1.1・9.7）：帳簿の形式の版、Repository ID（= 'BookId'）、組織 ID。

会計上の意味を持つ情報は置かない（DEC-004）。帳簿の ID は 'BookCreated' の帳簿 ID と一致しなければならず（INV-016）、
読込で各 Tx の @repository@ と照らし合わせる。組織 ID は Membership の組織と一致しなければならない。
組織のない既存の帳簿では組織 ID を書かない。
-}
module Infrastructure.Store.Identity
    ( bookFormat
    , identityFile
    , loadBookFormat
    , loadIdentity
    , loadIdentityOrganization
    , saveIdentity
    , saveIdentityWithOrganization
    )
where

import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Toml.Schema

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.UUID.Types qualified as UUID
import Toml qualified

import Domain.Book (BookId)
import Domain.Membership (OrganizationId)
import Domain.Shared.Id (Id (..))
import Infrastructure.Store.Layout (StoreError (..), readStrict, writeDurably)


-- | 帳簿の形式：2 = Canonical Store（@store/@ の保存オブジェクトと Manifest）。
bookFormat :: Int
bookFormat = 2


identityFile :: FilePath -> FilePath
identityFile root = root </> "owl.toml"


loadBookFormat :: FilePath -> IO (Either StoreError (Maybe Int))
loadBookFormat root = do
    let
        file = identityFile root
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else do
            bytes <- readStrict file
            pure case TE.decodeUtf8' bytes of
                Left _ -> Left (Unreadable file "UTF-8 でない")
                Right t -> case Toml.decode t of
                    Toml.Success _ (FormatOnly format) -> Right (Just format)
                    Toml.Failure es -> Left (Unreadable file (unwords es))


-- | まだなければ 'Nothing'。新しすぎる形式は 'UnsupportedFormat'、読めなければ 'Unreadable'。
loadIdentity :: FilePath -> IO (Either StoreError (Maybe BookId))
loadIdentity root = fmap (fmap fst) <$> loadIdentityFile root


-- | 組織 ID（書かれていなければ 'Nothing'）。
loadIdentityOrganization :: FilePath -> IO (Either StoreError (Maybe OrganizationId))
loadIdentityOrganization root = fmap (>>= snd) <$> loadIdentityFile root


loadIdentityFile :: FilePath -> IO (Either StoreError (Maybe (BookId, Maybe OrganizationId)))
loadIdentityFile root = do
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else do
            text <- TE.decodeUtf8' <$> readStrict file
            pure case text of
                Left _ -> Left (Unreadable file "UTF-8 でない")
                Right t -> Just <$> decodeIdentity t
    where
        file = identityFile root
        decodeIdentity t = do
            -- 形式を先に見る（新しい形式の知らない鍵を、壊れたファイルと取り違えない）
            format <- case Toml.decode t of
                Toml.Success _ (FormatOnly f) -> Right f
                Toml.Failure es -> Left (Unreadable file (unwords es))
            case compare format bookFormat of
                GT -> Left (UnsupportedFormat file format)
                LT -> Left (Unreadable file ("未知の帳簿の形式 " <> show format))
                EQ -> case Toml.decode t of
                    Toml.Success [] (IdentityFile book org) -> Right (book, org)
                    Toml.Success ws _ -> Left (Unreadable file (unwords ws))
                    Toml.Failure es -> Left (Unreadable file (unwords es))


-- | 書く（同じ ID なら同じ内容になる）。帳簿の最初の Tx の前に書く。
saveIdentity :: FilePath -> BookId -> IO ()
saveIdentity root book = saveIdentityWithOrganization root book Nothing


saveIdentityWithOrganization :: FilePath -> BookId -> Maybe OrganizationId -> IO ()
saveIdentityWithOrganization root (Id book) org =
    writeDurably root True (identityFile root) . TLE.encodeUtf8 . TL.fromStrict $
        T.unlines
            ( [ "# 帳簿の識別（設計書 9.1.1）。会計上の情報は置かない。"
              , "[book]"
              , "format = " <> T.show bookFormat
              , "id = \"" <> UUID.toText book <> "\""
              ]
                <> ["organization = \"" <> UUID.toText o <> "\"" | Just (Id o) <- [org]]
            )


newtype FormatOnly = FormatOnly Int


instance FromValue FormatOnly where
    fromValue = parseTableFromValue (FormatOnly <$> reqKeyOf "book" (parseTableFromValue formatKey))


data IdentityFile = IdentityFile BookId (Maybe OrganizationId)


instance FromValue IdentityFile where
    fromValue =
        parseTableFromValue
            ( uncurry IdentityFile
                <$> reqKeyOf
                    "book"
                    ( parseTableFromValue
                        ( (,)
                            <$> (formatKey *> reqKeyOf "id" bookIdOf)
                            <*> optKeyOf "organization" orgIdOf
                        )
                    )
            )


formatKey :: ParseTable l Int
formatKey = reqKey "format"


bookIdOf :: Value' l -> Matcher l BookId
bookIdOf v = do
    raw <- fromValue v
    maybe (failAt (Toml.valueAnn v) "not a book id") (pure . Id) (UUID.fromText raw)


orgIdOf :: Value' l -> Matcher l OrganizationId
orgIdOf v = do
    raw <- fromValue v
    maybe (failAt (Toml.valueAnn v) "not an organization id") (pure . Id) (UUID.fromText raw)
