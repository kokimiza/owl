-- | 復旧コード：24 語の生成・読取・表示（設計書 9.8.5）。
module Infrastructure.Crypto.Recovery.Code
    ( RecoveryCode (..)
    , uuid
    , dictionaryPath
    , newRecoveryCode
    , readRecoveryCode
    , displayRecoveryCode
    , recoveryWords
    , codeWord
    )
where

import Control.Monad (unless)
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.IO (Handle, hPutBuf)

import Crypto.Hash qualified as Hash
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.DataFile (findDataFile)


newtype RecoveryCode = RecoveryCode ScrubbedBytes


instance Show RecoveryCode where show _ = "<復旧コード>"


instance Eq RecoveryCode where
    RecoveryCode a == RecoveryCode b = BA.constEq a b


uuid :: UUID -> ByteString
uuid = LBS.toStrict . UUID.toByteString


-- | 語彙ファイルの場所（'findDataFile'）。見つからなければ、探した場所と対処を示して失敗する。
dictionaryPath :: IO FilePath
dictionaryPath =
    findDataFile "data/bip39-english.txt" >>= \case
        Right path -> pure path
        Left candidates ->
            fail
                ( "復旧コードの語彙ファイル（data/bip39-english.txt）が見つかりません。探した場所: "
                    <> unwords candidates
                    <> "。OWLをインストールするか、cabal run で実行するか、owl_datadir を設定してください。"
                )


-- BIP-39 English の 256 bit の乱数と 8 bit のチェックサム。
newRecoveryCode :: IO RecoveryCode
newRecoveryCode = do
    path <- dictionaryPath
    dictionary <- BC.lines <$> BS.readFile path
    unless
        ( length dictionary == 2048
            && (convertToBase Base16 (Hash.hashWith Hash.SHA256 (BC.unlines dictionary)) :: ByteString)
                == "2f5eed53a4727b4bf8880d8f3f199efc90e58503646d9ff8eff3a2ed3b24dbda"
        )
        (fail "復旧コードの語彙ファイルが不正")
    entropy <- getRandomBytes 32 :: IO ScrubbedBytes
    -- SHA-256 の先頭の 1 バイト（ダイジェストは常に 32 バイト）
    checksum <-
        maybe (fail "チェックサムを作れない") (pure . fst) (BS.uncons (BA.convert (Hash.hashWith Hash.SHA256 entropy)))
    let
        byte i =
            if i == 32
                then fromIntegral checksum
                else if i < 32 then fromIntegral (BA.index entropy i) else 0 :: Int
        index n =
            let
                (i, bit) = (11 * n) `divMod` 8
                window = shiftL (byte i) 16 .|. shiftL (byte (i + 1)) 8 .|. byte (i + 2)
            in
                shiftR window (13 - bit) .&. 2047
        vocabulary = Map.fromList (zip [0 ..] dictionary)
    words' <-
        maybe
            (fail "復旧コードの語彙ファイルが不正")
            pure
            ( traverse
                (\n -> (BA.convert :: ByteString -> ScrubbedBytes) <$> Map.lookup (index n) vocabulary)
                [0 .. 23 :: Int]
            )
    pure (RecoveryCode (mconcat (separate words')))
    where
        separate [] = []
        separate (w : ws) = w : concatMap (\word -> [BA.convert (" " :: ByteString), word]) ws


readRecoveryCode :: ByteString -> Either String RecoveryCode
readRecoveryCode input = case BC.words input of
    ws
        | length ws == 24 && all (BS.all (\c -> c >= 97 && c <= 122)) ws ->
            Right (RecoveryCode (BA.convert (BC.unwords ws)))
    _ -> Left "復旧コードは英小文字の 24 語"


displayRecoveryCode :: Handle -> RecoveryCode -> IO ()
displayRecoveryCode h (RecoveryCode raw) = BA.withByteArray raw (\p -> hPutBuf h p (BA.length raw))


{- | 画面に一度だけ示す 24 語（9.8.5）。
ponytail: 表示のために消去されない 'Text' へ写す。画面のメモリに残るのを避けるなら、描画を ScrubbedBytes から直接行う。
-}
recoveryWords :: RecoveryCode -> [Text]
recoveryWords (RecoveryCode raw) = T.words (TE.decodeLatin1 (BA.convert raw))


-- | @position@ 番目（1 から）の語。
codeWord :: Int -> RecoveryCode -> Maybe ScrubbedBytes
codeWord position (RecoveryCode raw) = case drop (position - 1) (zip starts (spaces <> [BA.length raw])) of
    (start, end) : _ | position >= 1 -> Just (BA.take (end - start) (BA.drop start raw))
    _ -> Nothing
    where
        spaces = [i | i <- [0 .. BA.length raw - 1], BA.index raw i == 32]
        starts = 0 : map (+ 1) spaces
