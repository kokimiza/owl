-- | 正規形の JSON の書き手と読み手（設計書 2.5）。読み手は正規形だけを通すので、読んだ後に書き直して比べなくてよい。
module Eyrie.Document.Canonical
    ( Commitment (..)
    , commitmentTo
    , renderPlain
    , renderCommitted
    , readPlain
    , readCommitted
    )
where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), get, state)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.List (intersperse)
import Data.Text (Text)
import Data.Void (Void, absurd)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char qualified as Char
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Eyrie.Digest
import Eyrie.Document
import Eyrie.Failure
import Eyrie.Name


-- | 抹消できる値の代わりに本文へ置く、ソルト付きのハッシュ。
newtype Commitment = Commitment ByteString
    deriving stock (Eq, Show)


commitmentTo :: Salt -> Plain -> Commitment
commitmentTo salt value = Commitment (hashFor "eyrie/redactable/1" [saltBytes salt, renderPlain value])


valueHash :: Text
valueHash = "sha256/redactable/1"


renderPlain :: Plain -> ByteString
renderPlain = strict . document absurd


renderCommitted :: Document Commitment -> ByteString
renderCommitted =
    strict . document \(Commitment hash) ->
        "{\"$hash\":{\"alg\":" <> string valueHash <> ",\"value\":" <> string (toHex hash) <> "}}"


strict :: Builder -> ByteString
strict = LBS.toStrict . Builder.toLazyByteString


document :: (r -> Builder) -> Document r -> Builder
document leaf = \case
    Null -> "null"
    Flag True -> "true"
    Flag False -> "false"
    Small (Int53 n) -> Builder.int64Dec n
    Written text -> string text
    List items -> "[" <> separated (document leaf <$> items) <> "]"
    Fields fields -> "{" <> separated (field <$> Map.toAscList fields) <> "}"
    Redactable r -> leaf r
    where
        separated = mconcat . intersperse ","
        field (FieldName name, value) = string name <> ":" <> document leaf value


string :: Text -> Builder
string text = "\"" <> escaped text <> "\""


-- | 引用符・逆斜線・制御文字だけを、決まった一通りの書き方にする（RFC 8785）。
escaped :: Text -> Builder
escaped text = TE.encodeUtf8Builder ordinary <> maybe mempty next (T.uncons rest)
    where
        (ordinary, rest) = T.break (\c -> c < ' ' || c == '"' || c == '\\') text
        next (c, more) = escape c <> escaped more


escape :: Char -> Builder
escape = \case
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\b' -> "\\b"
    '\t' -> "\\t"
    '\n' -> "\\n"
    '\f' -> "\\f"
    '\r' -> "\\r"
    c -> "\\u00" <> Builder.word8HexFixed (fromIntegral (Char.ord c))


type Reader = StateT ByteString (Either Unreadable)


readPlain :: ByteString -> Either Unreadable Plain
readPlain = readWith (refuse NotCanonical :: Reader Void)


readCommitted :: ByteString -> Either Unreadable (Document Commitment)
readCommitted = readWith do
    literal "\"$hash\":{\"alg\":"
    method <- quoted
    when (method /= valueHash) (lift (Left (Newer (ValueHash method))))
    literal ",\"value\":"
    hash <- maybe (refuse NotCanonical) pure . fromHex =<< quoted
    unless (BS.length hash == 32) (refuse NotCanonical)
    Commitment hash <$ literal "}}"


readWith :: Reader r -> ByteString -> Either Unreadable (Document r)
readWith leaf bytes = do
    (value, rest) <- runStateT (anyDocument leaf deepest) bytes
    if BS.null rest then Right value else Left (Broken NotCanonical)


-- | 配列と欄の入れ子の上限。深い入力でメモリを使い切らせない。
deepest :: Int
deepest = 64


refuse :: Fault -> Reader a
refuse = lift . Left . Broken


literal :: ByteString -> Reader ()
literal expected = do
    found <- state (BS.splitAt (BS.length expected))
    unless (found == expected) (refuse NotCanonical)


-- | 入れ子を、あと @room@ 段まで読む。
anyDocument :: Reader r -> Int -> Reader (Document r)
anyDocument leaf room =
    get >>= \rest -> case BS8.uncons rest of
        Just ('n', _) -> Null <$ literal "null"
        Just ('t', _) -> Flag True <$ literal "true"
        Just ('f', _) -> Flag False <$ literal "false"
        Just ('"', _) -> Written <$> quoted
        Just ('[', _) -> literal "[" *> nested (List <$> untilClosed "]" (const inner))
        Just ('{', _)
            | "{\"$" `BS.isPrefixOf` rest -> literal "{" *> (Redactable <$> leaf)
            | otherwise -> literal "{" *> nested (Fields . Map.fromDistinctAscList <$> untilClosed "}" field)
        _ -> Small <$> number
    where
        inner = anyDocument leaf (room - 1)
        nested reading = if room > 0 then reading else refuse TooDeep
        field previous = do
            name <- maybe (refuse NotCanonical) pure . fieldName =<< quoted
            unless (maybe True ((< name) . fst) previous) (refuse NotCanonical)
            literal ":"
            (name,) <$> inner


-- | 閉じる印まで、コンマで区切られたものを読む。一つ前に読んだものを渡す。
untilClosed :: ByteString -> (Maybe a -> Reader a) -> Reader [a]
untilClosed close item = do
    rest <- get
    if close `BS.isPrefixOf` rest then [] <$ literal close else item Nothing >>= more
    where
        more found = do
            rest <- get
            (found :)
                <$> if close `BS.isPrefixOf` rest
                    then [] <$ literal close
                    else literal "," *> item (Just found) >>= more


-- | 先頭の余分な零、@-0@、小数、指数、範囲の外を通さない。
number :: Reader Int53
number = do
    sign <- state (BS8.span (== '-'))
    digits <- state (BS8.span Char.isDigit)
    let
        magnitude = BS8.foldl' (\n c -> n * 10 + toInteger (Char.digitToInt c)) 0 digits
        canonical
            | digits == "0" = BS.null sign
            | otherwise =
                BS.length sign <= 1
                    && not (BS.null digits)
                    && BS.length digits <= 16
                    && not ("0" `BS.isPrefixOf` digits)
    unless canonical (refuse NotCanonical)
    maybe (refuse NotCanonical) pure (int53 (if BS.null sign then magnitude else negate magnitude))


quoted :: Reader Text
quoted = literal "\"" *> (T.concat <$> pieces)


pieces :: Reader [Text]
pieces = do
    ordinary <- state (BS.span (\w -> w >= 0x20 && w /= 0x22 && w /= 0x5c))
    text <- either (const (refuse NotCanonical)) pure (Utf8.decodeUtf8' ordinary)
    mark <- state (BS.splitAt 1)
    case mark of
        "\"" -> pure [text]
        "\\" -> (\c more -> text : T.singleton c : more) <$> escapedChar <*> pieces
        _ -> refuse NotCanonical


escapedChar :: Reader Char
escapedChar =
    state (BS.splitAt 1) >>= \case
        "\"" -> pure '"'
        "\\" -> pure '\\'
        "b" -> pure '\b'
        "t" -> pure '\t'
        "n" -> pure '\n'
        "f" -> pure '\f'
        "r" -> pure '\r'
        "u" -> do
            literal "00"
            code <- maybe (refuse NotCanonical) pure . fromHex . TE.decodeLatin1 =<< state (BS.splitAt 2)
            case Char.chr . fromIntegral <$> BS.unpack code of
                [c] | c < ' ' && c `notElem` ("\b\t\n\f\r" :: String) -> pure c
                _ -> refuse NotCanonical
        _ -> refuse NotCanonical
