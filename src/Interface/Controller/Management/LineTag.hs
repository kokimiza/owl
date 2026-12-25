-- | 明細の分類の書き方（@office=OFF@・@dept=営業@・@軸=値@）。コマンドの明細と画面の明細表で同じにする。
module Interface.Controller.Management.LineTag
    ( axisRequestOf
    , tagRequestOf
    , tagRequestText
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Input (AxisRequest (..), TagRequest (..))
import Domain.Shared.Text (isBlank)
import Interface.Catalog.Token (assignmentSign, axisTokens, tokenOf)


-- | 決まった語でなければ、利用者の分析軸の名前か短縮 ID として読む。
axisRequestOf :: Text -> AxisRequest
axisRequestOf word = fromMaybe (DimensionAxisRequest word) (lookup word axisTokens)


tagRequestOf :: Text -> Maybe TagRequest
tagRequestOf written = case T.breakOn assignmentSign written of
    (axis, rest)
        | Just value <- T.stripPrefix assignmentSign rest
        , not (isBlank axis)
        , not (isBlank value) ->
            Just (TagRequest (axisRequestOf (T.strip axis)) (T.strip value))
    _ -> Nothing


tagRequestText :: TagRequest -> Text
tagRequestText (TagRequest axis value) = word <> assignmentSign <> value
    where
        word = case axis of
            DimensionAxisRequest name -> name
            standard -> tokenOf axisTokens standard
