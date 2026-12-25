-- | 原本のファイル名とメディア種別の対応（設計書 6.3、FR-EVD-001）。保存区分の判定には使わない。
module Domain.Evidence.MediaType
    ( mediaTypeOf
    , mediaTypeExtension
    )
where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T


-- | ファイル名の拡張子から決まるメディア種別。分からなければ、決めつけずに一般のバイト列とする。
mediaTypeOf :: Text -> Text
mediaTypeOf fileName = fromMaybe "application/octet-stream" (lookup extension known)
    where
        extension = T.toLower (snd (T.breakOnEnd "." fileName))


-- | メディア種別を表す拡張子（@.@ を含まない）。分からなければ @bin@。
mediaTypeExtension :: Text -> Text
mediaTypeExtension media = maybe "bin" fst (find ((== media) . snd) known)


-- | 拡張子とメディア種別。同じ種別が二つあれば、先のものを拡張子として付ける。
known :: [(Text, Text)]
known =
    [ ("pdf", "application/pdf")
    , ("png", "image/png")
    , ("jpg", "image/jpeg")
    , ("jpeg", "image/jpeg")
    , ("gif", "image/gif")
    , ("csv", "text/csv")
    , ("txt", "text/plain")
    , ("json", "application/json")
    , ("xml", "application/xml")
    , ("xml", "text/xml")
    , ("eml", "message/rfc822")
    ]
