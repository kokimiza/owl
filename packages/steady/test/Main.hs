module Main (main) where

import Crypto.Error (CryptoFailable, maybeCryptoError)
import Data.ByteArray (ByteArrayAccess)
import Data.ByteString (ByteString)
import Data.Foldable (fold, for_)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec

import Crypto.Hash qualified as Raw
import Crypto.PubKey.Curve25519 qualified as RawX25519
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Sharing (Interruption (..), wrongAnswers)

import Steady.Argon2 qualified as Argon2
import Steady.ChaChaPoly1305 qualified as Cipher
import Steady.Ed25519 qualified as Ed
import Steady.HKDF qualified as HKDF
import Steady.HMAC qualified as HMAC
import Steady.Hash qualified as Hash
import Steady.Utf8 qualified as Utf8
import Steady.X25519 qualified as X25519


main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec spec


spec :: Spec
spec = do
    describe "一つの未計算の値を、複数のスレッドが求め、途中で止められても、正しい値だけを返す" do
        steady "SHA-256" 10000 (bytes . Hash.hashWith Hash.SHA256 . message)
        steady "SHA-256（分けて渡す）" 10000 (bytes . Hash.hashParts Hash.SHA256 . (: ["a"]) . message)
        steady "HMAC" 10000 (bytes . HMAC.hmac seed . message)
        steady "HKDF" 10000 ((\input -> HKDF.derive "salt" input "info" 32 :: ByteString) . message)
        steady "封をする" 10000 (passed . Cipher.seal seed nonce "aad" . message)
        steady "開く" 10000 (unsealed "aad" . resealed)
        steady "Ed25519 の公開鍵" 10000 (fmap (bytes . Ed.toPublic) . passed . Ed.secretKey . short)
        steady
            "Ed25519 の署名"
            10000
            (\n -> bytes . (\key -> Ed.sign key (Ed.toPublic key) (message n)) <$> passed (Ed.secretKey seed))
        steady
            "Ed25519 の検証"
            5000
            ( \n ->
                (\key -> Ed.verify (Ed.toPublic key) (message n) (Ed.sign key (Ed.toPublic key) (message n)))
                    <$> passed (Ed.secretKey seed)
            )
        steady "X25519 の公開鍵" 10000 (fmap (bytes . X25519.toPublic) . passed . X25519.secretKey . short)
        steady "X25519 の鍵交換" 10000 (exchanged . short)
        steady
            "Argon2"
            500
            ( \n ->
                passed
                    ( Argon2.hash
                        (Argon2.Options 1 64 1 Argon2.Argon2id Argon2.Version13)
                        (message n)
                        (BS.take 16 seed)
                        32
                        :: CryptoFailable ByteString
                    )
            )

        steady "UTF-8 の復号" 1000 (either (const Nothing) (Just . T.length) . Utf8.decodeUtf8' . long)
        steady "UTF-8 でないものの復号" 1000 (either (const Nothing) (Just . T.length) . Utf8.decodeUtf8' . broken)
        steady "UTF-8 でないものの、置き換えて読む復号" 1000 (T.any (== '\xfffd') . Utf8.decodeUtf8Lenient . broken)

    describe "この試験の状況は、crypton をそのまま使うと誤った値を返させる" do
        it "SHA-256 か X25519 で、誤った値が出る" do
            let
                raw = BA.convert . Raw.hashWith Raw.SHA256 . message :: Int -> ByteString
                rawExchange n = do
                    secret <- passed (RawX25519.secretKey (short n))
                    other <- passed (RawX25519.secretKey seed)
                    pure (bytes (RawX25519.dh (RawX25519.toPublic secret) other))
            hashes <- wrongAnswers Uninterrupted 10000 (bytes (Hash.hashWith Hash.SHA256 (message 0))) raw
            exchanges <- wrongAnswers Interrupted 10000 (exchanged (short 0)) rawExchange
            if hashes + exchanges > 0
                then hashes + exchanges `shouldSatisfy` (> 0)
                else pendingWith "この環境では再現しない（上の試験が通っても、直ったことの証拠にならない）"

        it "UTF-8 でないものを、UTF-8 と判定する" do
            passing <- wrongAnswers Interrupted 1000 False (BS.isValidUtf8 . broken)
            if passing > 0
                then passing `shouldSatisfy` (> 0)
                else pendingWith "この環境では再現しない（上の試験が通っても、直ったことの証拠にならない）"

    describe "text と同じ値を返す" do
        it "短いもの・長いもの・UTF-8 でないもの" do
            for_ ["", "a", BS.take 9 (long 0), long 0, BS.take 3 (long 0) <> "\xff", broken 0, "\xed\xa0\x80"] \input -> do
                Utf8.decodeUtf8' input `shouldBe` TE.decodeUtf8' input
                Utf8.decodeUtf8Lenient input `shouldBe` TE.decodeUtf8Lenient input
            Utf8.decodeUtf8 (long 0) `shouldBe` TE.decodeUtf8 (long 0)

    describe "crypton と同じ値を返す" do
        it "SHA-256・分けて渡した SHA-256" do
            bytes (Hash.hashWith Hash.SHA256 seed) `shouldBe` bytes (Raw.hashWith Raw.SHA256 seed)
            bytes (Hash.hashParts Hash.SHA256 ["ab", "", "c"])
                `shouldBe` bytes (Raw.hashWith Raw.SHA256 ("abc" :: ByteString))
        it "HMAC（RFC 4231 の 2 番）・HKDF（RFC 5869 の 1 番）" do
            bytes (HMAC.hmac ("Jefe" :: ByteString) "what do ya want for nothing?")
                `shouldBe` BS.pack
                    [ 0x5b
                    , 0xdc
                    , 0xc1
                    , 0x46
                    , 0xbf
                    , 0x60
                    , 0x75
                    , 0x4e
                    , 0x6a
                    , 0x04
                    , 0x24
                    , 0x26
                    , 0x08
                    , 0x95
                    , 0x75
                    , 0xc7
                    , 0x5a
                    , 0x00
                    , 0x3f
                    , 0x08
                    , 0x9d
                    , 0x27
                    , 0x39
                    , 0x83
                    , 0x9d
                    , 0xec
                    , 0x58
                    , 0xb9
                    , 0x64
                    , 0xec
                    , 0x38
                    , 0x43
                    ]
            BS.take 8 (HKDF.derive (BS.pack [0 .. 12]) (BS.replicate 22 0x0b) (BS.pack [0xf0 .. 0xf9]) 42)
                `shouldBe` BS.pack [0x3c, 0xb2, 0x5f, 0x25, 0xfa, 0xac, 0xd5, 0x7a]
        it "封をしたものは開き、変えたもの・短いものは開かない" do
            let
                opened = unsealed "aad"
                sealed = fold (passed (Cipher.seal seed nonce "aad" (message 0)))
            opened sealed `shouldBe` Just (Just (message 0))
            opened (BS.map (+ 1) sealed) `shouldBe` Just Nothing
            opened (BS.drop 1 sealed) `shouldBe` Just Nothing
            opened "short" `shouldBe` Just Nothing
            unsealed "other" sealed `shouldBe` Just Nothing
            passed (Cipher.seal seed "short" "aad" (message 0)) `shouldBe` Nothing
        it "違う本文の署名は通さない" do
            let
                verified :: ByteString -> Maybe Bool
                verified said = do
                    key <- passed (Ed.secretKey seed)
                    pure (Ed.verify (Ed.toPublic key) said (Ed.sign key (Ed.toPublic key) (message 0)))
            verified (message 0) `shouldBe` Just True
            verified "other" `shouldBe` Just False
    where
        steady name rounds compute =
            it name do
                wrongAnswers Uninterrupted rounds (compute 0) compute `shouldReturn` 0
                wrongAnswers Interrupted rounds (compute 0) compute `shouldReturn` 0
        exchanged raw = do
            secret <- passed (X25519.secretKey raw)
            other <- passed (X25519.secretKey seed)
            pure (bytes (X25519.dh (X25519.toPublic secret) other))
        resealed n = fold (passed (Cipher.seal seed nonce "aad" (message n)))
        unsealed :: ByteString -> ByteString -> Maybe (Maybe ByteString)
        unsealed aad = passed . Cipher.open seed nonce aad
        nonce = BS.replicate 24 7


-- | どの番号でも同じ中身の、新しい入力。番号ごとに未計算の値を作り直すために使う。
message, short :: Int -> ByteString
message n = BS.replicate (4208 + min 0 n) 0x78
short n = BS.replicate (32 + min 0 n) 0x79


{- | 百万バイトを超える入力。その長さから、UTF-8 の検査は @safe@ の C 呼び出しになる。

写さずに切り出すので、何度作っても遅くならない。@broken@ は、UTF-8 に現れないバイトを途中に持つ。
-}
long, broken :: Int -> ByteString
long n = BS.take (BS.length wholeText + min 0 n) wholeText
broken n = BS.take (BS.length brokenText + min 0 n) brokenText


wholeText, brokenText :: ByteString
wholeText = fold (replicate 200_000 "\xe4\xbb\x95\xe8\xa8\xb3")
brokenText = BS.take 600_000 wholeText <> "\xff" <> BS.drop 600_000 wholeText
{-# NOINLINE wholeText #-}
{-# NOINLINE brokenText #-}


seed :: ByteString
seed = BS.replicate 32 0x6b


bytes :: ByteArrayAccess a => a -> ByteString
bytes = BA.convert


passed :: CryptoFailable a -> Maybe a
passed = maybeCryptoError
