-- | 一覧の応答の読み取り。
module Infrastructure.Storage.S3.Listing
    ( parseList
    , xmlText
    , xmlTextIn
    , unescapeXml
    )
where

import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Text (Text)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


parseList :: ByteString -> [(Text, Integer)]
parseList body =
    [ (key, size)
    | chunk <- drop 1 (T.splitOn "<Contents>" (TE.decodeUtf8Lenient body))
    , Just key <- [xmlTextIn "Key" chunk]
    , Just sizeText <- [xmlTextIn "Size" chunk]
    , not (T.null sizeText)
    , T.all isDigit sizeText
    , let
        size = read (T.unpack sizeText)
    ]


xmlText :: Text -> ByteString -> Maybe Text
xmlText name body = xmlTextIn name (TE.decodeUtf8Lenient body)


xmlTextIn :: Text -> Text -> Maybe Text
xmlTextIn name text = case T.splitOn ("<" <> name <> ">") text of
    _ : rest : _ -> case T.splitOn ("</" <> name <> ">") rest of
        value : _ -> Just (unescapeXml value)
        [] -> Nothing
    _ -> Nothing


unescapeXml :: Text -> Text
unescapeXml =
    T.replace "&lt;" "<"
        . T.replace "&gt;" ">"
        . T.replace "&quot;" "\""
        . T.replace "&apos;" "'"
        . T.replace "&amp;" "&"
