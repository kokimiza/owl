-- | 何に署名するか（設計書 2.3）。署名と検証の関数は、利用側が渡す（FR-EYR-027）。
module Eyrie.Format.Signature
    ( Signature (..)
    , SignedMessage (..)
    , Checked (..)
    , messageFor
    , signatureDocument
    , aSignature
    , contentOf
    , readContent
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE

import Eyrie.Commit (DigestName (..))
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Failure
import Eyrie.Format.Bytes
import Eyrie.Format.Fields


data Signature = Signature {
    signatureScheme :: !Text
    , signatureBytes :: !ByteString
    }
    deriving stock (Eq, Show)


newtype SignedMessage = SignedMessage ByteString
    deriving stock (Eq, Show)


-- | 署名を調べた結果。知らない方式は、間違いではなく、まだ検査できない（FR-EYR-028）。
data Checked
    = Genuine
    | Forged
    | UnknownScheme
    deriving stock (Eq, Show)


-- | 用途、署名の方式、ダイジェストの方式、ダイジェスト。方式の名前も含めるので、別の方式の値に署名を使い回せない。
messageFor :: ByteString -> Text -> DigestName -> ByteString -> SignedMessage
messageFor purpose scheme (DigestName method) digest =
    SignedMessage (BS.intercalate "\0" [purpose, TE.encodeUtf8 scheme, TE.encodeUtf8 method, digest])


signatureDocument :: Signature -> Document r
signatureDocument (Signature scheme bytes) = object [("scheme", Written scheme), ("value", Written (toHex bytes))]


aSignature :: Document r -> Either Unreadable Signature
aSignature = record (Signature <$> field "scheme" aText <*> field "value" (bytesOf Just))


-- | 封筒の中身：本文と封を、長さを付けて並べる（設計書 2.2）。
contentOf :: ByteString -> ByteString -> ByteString
contentOf body closing = LBS.toStrict (Builder.toLazyByteString (measured body <> measured closing))


readContent :: ByteString -> Either Unreadable (ByteString, ByteString)
readContent content = maybe (Left (Broken BadLength)) Right do
    (body, more) <- takeMeasured content
    (closing, "") <- takeMeasured more
    pure (body, closing)
