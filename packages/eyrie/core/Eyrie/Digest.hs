-- | 用途を区別した SHA-256 と、十六進（設計書 2.3、2.6）。
module Eyrie.Digest
    ( Methods
    , standardMethods
    , Digests (..)
    , standardDigests
    , sha256Commit
    , hashFor
    , keyedNameFor
    , toHex
    , fromHex
    )
where

import Crypto.Hash (SHA256)
import Data.ByteArray (ByteArrayAccess)
import Data.ByteArray.Encoding (Base (..), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)

import Crypto.Hash qualified as Hash
import Crypto.MAC.HMAC qualified as HMAC
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE

import Eyrie.Commit (DigestName)


-- | 計算できる、コミットのダイジェストの方式。足すときに、古いコミットは計算し直さない（FR-EYR-108）。
type Methods = Map DigestName (ByteString -> ByteString)


standardMethods :: Methods
standardMethods = Map.singleton sha256Commit (hashFor "eyrie/commit/1" . pure)


sha256Commit :: DigestName
sha256Commit = "sha256/commit/1"


{- | 読める方式と、新しいコミットに使う方式。

公開する側では中身を見せず、標準のものだけを渡せるようにする。利用側が、弱い方式を足せないようにするためである。
-}
data Digests = Digests {
    methods :: Methods
    , forNew :: DigestName
    -- ^ 統合には使わない。統合の方式は、統合の規則の版で決まる（FR-EYR-107）
    }


standardDigests :: Digests
standardDigests = Digests standardMethods sha256Commit


-- | 用途の名前に NUL を続けてから、中身をつなぐ。用途の違うハッシュは、同じ中身でも一致しない。
hashFor :: ByteString -> [ByteString] -> ByteString
hashFor purpose parts =
    BA.convert (Hash.hashFinalize (Hash.hashUpdates (Hash.hashInit @SHA256) (purpose : "\0" : parts)))


-- | 鍵を持つ者だけが計算できる、16 バイトの名前（設計書 2.4、2.7）。
keyedNameFor :: ByteArrayAccess key => key -> ByteString -> [ByteString] -> ByteString
keyedNameFor key purpose parts =
    BS.take
        16
        (BA.convert (HMAC.finalize (HMAC.updates (HMAC.initialize @_ @SHA256 key) (purpose : "\0" : parts))))


toHex :: ByteString -> Text
toHex = TE.decodeLatin1 . convertToBase Base16


-- | 小文字だけを受け付ける。同じバイト列の書き方を、一つに限るためである。
fromHex :: Text -> Maybe ByteString
fromHex text = case convertFromBase Base16 (TE.encodeUtf8 text) of
    Right bytes | toHex bytes == text -> Just bytes
    _ -> Nothing
