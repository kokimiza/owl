-- | 利用側とやり取りする値（設計書 2.5、2.6）。正規形で書けないものは、作れない。
module Eyrie.Document
    ( Document (..)
    , Plain
    , Int53 (..)
    , int53
    , fromInt53
    , FieldName (..)
    , fieldName
    , fieldNameText
    )
where

import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Void (Void)

import Data.Char qualified as Char
import Data.Text qualified as T


-- | @r@ は、抹消できる値を置く所の型。書く側は中身を、本文はハッシュを置く。
data Document r
    = Null
    | Flag Bool
    | Small Int53
    | Written Text
    | List [Document r]
    | Fields (Map FieldName (Document r))
    | Redactable r
    deriving stock (Eq, Foldable, Functor, Show, Traversable)


-- | 抹消できる値を含まない。抹消できる値の中身はこの型なので、入れ子にできない。
type Plain = Document Void


-- | 絶対値が 2 の 53 乗未満の整数。ほかの言語の実装でも丸められない範囲（FR-EYR-104）。
newtype Int53 = Int53 Int64
    deriving newtype (Eq, Ord, Show)


int53 :: Integer -> Maybe Int53
int53 n
    | abs n < 2 ^ (53 :: Int) = Just (Int53 (fromInteger n))
    | otherwise = Nothing


fromInt53 :: Int53 -> Integer
fromInt53 (Int53 n) = toInteger n


{- | 英数字と @_@ と @-@ だけからなる。@$@ で始まる名前は eyrie が使うので、ここでは作れない。
文字列のリテラルからも作れない。'fieldName' を通らない道になるためである。
-}
newtype FieldName = FieldName Text
    deriving newtype (Eq, Ord, Show)


fieldNameText :: FieldName -> Text
fieldNameText (FieldName text) = text


fieldName :: Text -> Maybe FieldName
fieldName text
    | not (T.null text) && T.all allowed text = Just (FieldName text)
    | otherwise = Nothing
    where
        allowed c = Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c || c == '_' || c == '-'
