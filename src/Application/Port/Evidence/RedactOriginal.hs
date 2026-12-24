-- | 証憑の原本の例外的な削除の宣言の入出力。
module Application.Port.Evidence.RedactOriginal
    ( RedactOriginalRequest (..)
    , RedactOriginalResponse (..)
    )
where

import Data.Text (Text)


data RedactOriginalRequest = RedactOriginalRequest {
    roEvidence :: Text
    , roReason :: Text
    }
    deriving stock (Eq, Show)


-- | 削除を宣言した証憑の短縮 ID。
newtype RedactOriginalResponse = RedactOriginalResponse {responseRedacted :: Text}
    deriving stock (Eq, Show)
