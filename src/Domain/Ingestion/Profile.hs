{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 取込の列の対応（読み方の値オブジェクト。設計書 6.4.4）。
module Domain.Ingestion.Profile
    ( Encoding (..)
    , Column (..)
    , DateFormat (..)
    , AmountColumns (..)
    , NegativeFormat (..)
    , AmountFormat (..)
    , ProfileInput (..)
    , ProfileRef (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)


data Encoding = Utf8 | Cp932 deriving stock (Data, Eq, Generic, Show)


data Column = Named Text | Numbered Int deriving stock (Data, Eq, Generic, Show)


data DateFormat = YmdSlash | YmdHyphen deriving stock (Data, Eq, Generic, Show)


data AmountColumns = Signed Column | InOut Column Column deriving stock (Data, Eq, Generic, Show)


data NegativeFormat = Minus | Triangle | Parentheses deriving stock (Data, Eq, Generic, Show)


data AmountFormat = AmountFormat Bool NegativeFormat deriving stock (Data, Eq, Generic, Show)


data ProfileInput = ProfileInput {
    profileEncoding :: Encoding
    , profileDelimiter :: Char
    , profileHeaderRows :: Int
    , profileDate :: (Column, DateFormat)
    , profileAmount :: AmountColumns
    , profileAmountFormat :: AmountFormat
    , profileDescription :: [Column]
    , profileCounterparty :: Maybe Column
    , profileReference :: Maybe Column
    , profileBalance :: Maybe Column
    }
    deriving stock (Data, Eq, Generic, Show)


data ProfileRef = ProfileRef Text Integer deriving stock (Data, Eq, Generic, Ord, Show)
