-- | 形式の試験で使う、決まった値と生成器。
module FormatSamples
    ( expected
    , saltOf
    , isLeftWith
    , plainValue
    , theRecord
    , aKey
    , theKey
    , nameOf
    , nonceOf
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Test.Hspec
import Test.QuickCheck hiding (Small)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Eyrie.Document
import Eyrie.Format.Envelope
import Eyrie.Name


-- | 固定の試験データの組み立てにだけ使う。
expected :: String -> Maybe a -> a
expected what = fromMaybe (errorWithoutStackTrace ("試験データを作れない：" <> what))


theRecord :: RecordName
theRecord = expected "記録の名前" (recordName (BS.replicate 16 0x11))


aKey :: Int -> RecordKey
aKey n = expected "鍵" (recordKey (BA.convert (BS.replicate 32 (fromIntegral n))))


theKey :: RecordKey
theKey = aKey 0x22


nameOf :: Int -> Name
nameOf n = expected "名前" (mkName (BS.replicate 15 0x44 <> BS.singleton (fromIntegral n)))


saltOf :: Int -> Salt
saltOf n = expected "ソルト" (mkSalt (BS.replicate 31 0x55 <> BS.singleton (fromIntegral n)))


nonceOf :: Int -> Nonce
nonceOf n = expected "使い捨ての値" (mkNonce (BS.replicate 23 0x66 <> BS.singleton (fromIntegral n)))


isLeftWith :: (Eq a, Show a) => Either a b -> a -> Expectation
isLeftWith result reason = either Just (const Nothing) result `shouldBe` Just reason


anyText :: Gen Text
anyText =
    T.pack
        <$> resize
            12
            ( listOf
                ( frequency
                    [ (6, choose (' ', '~'))
                    , (2, choose ('\0', '\x1f'))
                    , (1, elements "\"\\/\x7f")
                    , (2, elements "日本語é😀\x10ffff\xfffd")
                    ]
                )
            )


anyInt53 :: Gen Int53
anyInt53 =
    expected "整数" . int53
        <$> oneof
            [ choose (-20, 20)
            , elements [2 ^ (53 :: Int) - 1, 1 - 2 ^ (53 :: Int)]
            , choose (-(10 ^ (15 :: Int)), 10 ^ (15 :: Int))
            ]


anyField :: Gen FieldName
anyField = expected "欄の名前" . fieldName . T.pack <$> resize 4 (listOf1 (elements "abzAZ09_-"))


documentWith :: [(Int, Gen (Document r))] -> Int -> Gen (Document r)
documentWith leaves size = frequency (scalars <> leaves <> containers)
    where
        scalars =
            [ (1, pure Null)
            , (1, Flag <$> arbitrary)
            , (2, Small <$> anyInt53)
            , (3, Written <$> anyText)
            ]
        containers
            | size <= 0 = []
            | otherwise =
                [(3, List <$> children), (3, Fields . Map.fromList <$> small ((,) <$> anyField <*> child))]
        child = documentWith leaves (size `div` 2)
        children = small child
        small :: Gen a -> Gen [a]
        small g = choose (0, 4) >>= \n -> vectorOf n g


plainValue :: Gen Plain
plainValue = documentWith [] 8
