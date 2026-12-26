-- | 正規形の JSON の書き手と読み手（設計書 2.5）。
module CanonicalSpec (spec) where

import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import Data.Char (ord)
import Data.Either (isRight)
import Data.Foldable (for_)
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck hiding (Small)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8

import Eyrie.Document
import Eyrie.Document.Canonical
import Eyrie.Failure
import Eyrie.Format.Fields (object)
import FormatSamples


spec :: Spec
spec = describe "正規形の JSON（FR-EYR-018、104、105）" do
    it "書いたものを読むと、元の値に戻る" $ forAll plainValue \value ->
        readPlain (renderPlain value) === Right value

    it "読めたなら、書き直すと同じバイト列になる" $ checkCoverage $ forAll scrambled \bytes ->
        let
            result = readPlain bytes
        in
            cover 5 (isRight result) "読めた"
                $ cover 30 (not (isRight result)) "断った"
                $ either (const (property True)) (\value -> renderPlain value === bytes) result

    it "決まった例を、決まったバイト列で書く" do
        renderPlain
            ( object
                [ ("b", List [Null, Flag True, Flag False, Small (Int53 (-7))])
                , ("B", Written "a\"\\\b\t\n\f\r\x01\x1f\x7f/é😀")
                , ("a-1", object [])
                ]
            )
            `shouldBe` "{\"B\":\"a\\\"\\\\\\b\\t\\n\\f\\r\\u0001\\u001f\x7f/\xc3\xa9\xf0\x9f\x98\x80\",\"a-1\":{},\"b\":[null,true,false,-7]}"

    describe "JSON としては読めても、正規形でなければ断る" $
        for_ notCanonical \(why, bytes) ->
            it why (readPlain bytes `isLeftWith` Broken NotCanonical)

    it "とても長い数は、計算せずに断る" do
        result <- timeout 5000000 (evaluate (readPlain (BS8.replicate 1000000 '9')))
        result `shouldBe` Just (Left (Broken NotCanonical))

    it "整数は 2 の 53 乗の手前まで（FR-EYR-104）" do
        int53 (2 ^ (53 :: Int) - 1) `shouldBe` Just (Int53 9007199254740991)
        int53 (2 ^ (53 :: Int)) `shouldBe` Nothing
        int53 (negate (2 ^ (53 :: Int))) `shouldBe` Nothing
        readPlain "9007199254740991" `shouldBe` Right (Small (Int53 9007199254740991))
        readPlain "-9007199254740991" `shouldBe` Right (Small (Int53 (-9007199254740991)))

    it "欄の名前は英数字と _ と - に限り、eyrie の $ は作れない" do
        fmap fieldName ["amount", "A_b-9"] `shouldBe` [Just (FieldName "amount"), Just (FieldName "A_b-9")]
        fmap fieldName ["", "$hash", "金額", "a b", "a\"", "a.b"] `shouldBe` replicate 6 Nothing

    it "入れ子は 64 段まで読み、それより深ければ断る" do
        readPlain (nested 64) `shouldSatisfy` isRight
        readPlain (nested 65) `isLeftWith` Broken TooDeep
        readPlain (BS8.replicate 3000000 '[') `isLeftWith` Broken TooDeep
        readPlain (BS.concat (replicate 65 "{\"a\":")) `isLeftWith` Broken TooDeep

    it "抹消できる値のハッシュは、方式を知らなければ「新しい」とする" do
        readCommitted "{\"$hash\":{\"alg\":\"sha256/redactable/2\",\"value\":\"00\"}}"
            `isLeftWith` Newer (ValueHash "sha256/redactable/2")
        readCommitted "{\"$hash\":{\"alg\":\"sha256/redactable/1\",\"value\":\"00\"}}"
            `isLeftWith` Broken NotCanonical
        readPlain (renderCommitted (Redactable (commitmentTo (saltOf 1) Null)))
            `isLeftWith` Broken NotCanonical
        readCommitted (renderCommitted (Redactable (commitmentTo (saltOf 1) Null)))
            `shouldBe` Right (Redactable (commitmentTo (saltOf 1) Null))

    it "ソルトか値が違えば、ハッシュも違う" do
        commitmentTo (saltOf 1) Null `shouldNotBe` commitmentTo (saltOf 2) Null
        commitmentTo (saltOf 1) Null `shouldNotBe` commitmentTo (saltOf 1) (Flag False)
    where
        nested n = BS8.replicate n '[' <> BS8.replicate n ']'


notCanonical :: [(String, ByteString)]
notCanonical =
    [ ("空", "")
    , ("前の空白", " 1")
    , ("後ろの空白", "1 ")
    , ("後ろの改行", "null\n")
    , ("配列の中の空白", "[1, 2]")
    , ("コロンの後の空白", "{\"a\": 1}")
    , ("欄の並びが違う", "{\"b\":1,\"a\":2}")
    , ("欄の重複", "{\"a\":1,\"a\":1}")
    , ("最後のコンマ", "[1,]")
    , ("欄の後のコンマ", "{\"a\":1,}")
    , ("先頭のコンマ", "[,1]")
    , ("閉じていない", "[1")
    , ("小数", "1.0")
    , ("指数", "1e0")
    , ("負の零", "-0")
    , ("先頭の零", "01")
    , ("正の符号", "+1")
    , ("二つの符号", "--1")
    , ("符号だけ", "-")
    , ("2 の 53 乗", "9007199254740992")
    , ("負の 2 の 53 乗", "-9007199254740992")
    , ("斜線のエスケープ", "\"\\/\"")
    , ("文字の別のエスケープ", "\"\\u0041\"")
    , ("改行を番号で書く", "\"\\u000a\"")
    , ("大文字の十六進", "\"\\u001F\"")
    , ("生の制御文字", "\"\n\"")
    , ("代用対", "\"\\ud83d\\ude00\"")
    , ("途中で切れたエスケープ", "\"\\u00\"")
    , ("壊れた UTF-8", "\"\xff\"")
    , ("長すぎる UTF-8", "\"\xc0\x80\"")
    , ("代用符号の UTF-8", "\"\xed\xa0\x80\"")
    , ("途中で切れた UTF-8", "\"\xe3\x81\"")
    , ("先頭の BOM", "\xef\xbb\xbf\x31")
    , ("ASCII でない欄", "{\"\xc3\xa9\":1}")
    , ("空の欄の名前", "{\"\":1}")
    , ("$ で始まる欄", "{\"$x\":1}")
    , ("大文字の真偽", "True")
    , ("続く余分な値", "1null")
    , ("引用符のない欄", "{a:1}")
    ]


-- | 正しい本文を、少しだけ変えたもの。
scrambled :: Gen ByteString
scrambled = do
    bytes <- renderPlain <$> plainValue
    at <- choose (0, BS.length bytes)
    let
        (front, back) = BS.splitAt at bytes
    oneof
        [ pure bytes
        , (\w -> front <> BS.cons w (BS.drop 1 back)) <$> inserted
        , (\w -> front <> BS.cons w back) <$> inserted
        , pure (front <> BS.drop 1 back)
        , pure front
        ]
    where
        inserted =
            oneof
                [(fromIntegral . ord <$> elements (" \n,:[]{}\"\\0123456789-ntfu.eE$a" :: String)), choose (0, 255)]
