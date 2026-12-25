-- | 名前・摘要などの、利用者が書く文字列の判定。
module Domain.Shared.Text
    ( isBlank
    )
where

import Data.Text (Text)

import Data.Text qualified as T


-- | 空か、空白だけか。
isBlank :: Text -> Bool
isBlank = T.null . T.strip
