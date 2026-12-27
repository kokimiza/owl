{- | XChaCha20-Poly1305（'Steady'）。途中の状態は渡さず、封をする・開くを一つの計算にする。
途中の状態を外で組み合わせると、そこがまた二重に走りうるため。
-}
module Steady.ChaChaPoly1305 (seal, open) where

import Crypto.Error (CryptoFailable (..))
import Data.ByteArray (ByteArray, ByteArrayAccess)
import Data.ByteString (ByteString)

import Crypto.Cipher.ChaChaPoly1305 qualified as Cipher
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS

import Steady (exclusively)


-- | 鍵・24 バイトの nonce・認証するだけの値・平文から、暗号文と 16 バイトの認証タグをつないだものを作る。
seal
    :: (ByteArray plain, ByteArrayAccess key)
    => key -> ByteString -> ByteString -> plain -> CryptoFailable ByteString
seal key nonce aad plain =
    key `seq` nonce `seq` aad `seq` plain `seq` exclusively case initial key nonce aad of
        CryptoFailed e -> CryptoFailed e
        CryptoPassed start ->
            let
                (encrypted, end) = Cipher.encrypt plain start
                sealed = BA.convert encrypted <> BA.convert (Cipher.finalize end)
            in
                sealed `seq` CryptoPassed sealed


-- | 認証に通らなければ 'Nothing'。
open
    :: (ByteArray plain, ByteArrayAccess key)
    => key -> ByteString -> ByteString -> ByteString -> CryptoFailable (Maybe plain)
open key nonce aad sealed =
    key `seq` nonce `seq` aad `seq` sealed `seq` exclusively case initial key nonce aad of
        CryptoFailed e -> CryptoFailed e
        CryptoPassed start ->
            let
                (encrypted, tag) = BS.splitAt (BS.length sealed - 16) sealed
                (plain, end) = Cipher.decrypt (BA.convert encrypted) start
            in
                if BA.constEq tag (Cipher.finalize end)
                    then plain `seq` CryptoPassed (Just plain)
                    else CryptoPassed Nothing


initial :: ByteArrayAccess key => key -> ByteString -> ByteString -> CryptoFailable Cipher.State
initial key nonce aad = do
    secret <- Cipher.key key
    start <- Cipher.nonce24 nonce
    pure (Cipher.finalizeAAD (Cipher.appendAAD aad (Cipher.initializeX secret start)))
