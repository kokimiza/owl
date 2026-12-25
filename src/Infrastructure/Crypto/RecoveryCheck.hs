{- | 復旧コードを書き留めたことの確かめ（設計書 9.8.5）。

24 語のうち 2 語を打ち直してもらう。場所は毎回ランダムに選ぶ。いつも同じ場所を尋ねると、その 2 語だけを控えれば通り、
全体を書き留めたことを確かめられない。半分だけ控えた場合も通さないよう、前半と後半から一つずつ選ぶ。
-}
module Infrastructure.Crypto.RecoveryCheck
    ( RecoveryCheck (..)
    , recoveryChecks
    , chooseRecoveryCheck
    , isConfirmedBy
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.List.NonEmpty qualified as NE

import Infrastructure.Crypto.Recovery (RecoveryCode, codeWord)


-- | 尋ねる語の場所（1 から 24）。
data RecoveryCheck = RecoveryCheck {
    askedFirst :: Int
    , askedSecond :: Int
    }
    deriving stock (Eq, Ord, Show)


-- | 尋ねてよい場所の組。同じ語になる組は、順を取り違えても通るので除く。
recoveryChecks :: RecoveryCode -> [RecoveryCheck]
recoveryChecks code =
    [RecoveryCheck i j | i <- [1 .. 12], j <- [13 .. 24], codeWord i code /= codeWord j code]


chooseRecoveryCheck :: RecoveryCode -> IO RecoveryCheck
chooseRecoveryCheck code = do
    random <- getRandomBytes 8
    let
        -- 組は多くても 144 なので、64 bit の余りの偏りは無視できる
        number = BS.foldl' (\n byte -> n * 256 + toInteger byte) 0 random
        choices = fromMaybe (RecoveryCheck 1 24 :| []) (nonEmpty (recoveryChecks code))
        skipped = fromInteger (number `mod` toInteger (NE.length choices))
    pure (NE.head (fromMaybe choices (nonEmpty (NE.drop skipped choices))))


-- | 打ち直した 2 語が、尋ねた場所の語に一致するか。
isConfirmedBy :: RecoveryCheck -> RecoveryCode -> ByteString -> ByteString -> Bool
isConfirmedBy check code first second = matches (askedFirst check) first && matches (askedSecond check) second
    where
        matches position word = maybe False (`BA.constEq` word) (codeWord position code)
