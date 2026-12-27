{- | 自由記述の値を隠した比べ方（設計書 9.15.1、eyrie の設計書 8.4）。

抹消できる値は、端末によって残っていたり消えていたりする。届いた記録を確かめ直すときに中身を比べると、
値を消した端末とまだの端末で採否が食い違う。そこで、書いてあるかどうかだけを比べる。
-}
module Domain.Redaction.Concealment
    ( isSameButForWording
    , wordingOf
    )
where

import Control.Monad.State.Strict (State, evalState, state)
import Data.Data (Data, cast, constrFields, gmapM, gmapQ, gmapT, toConstr)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Redaction (redactableFields)


-- | 抹消できる欄の文字列の中身を除けば、同じ値か。
isSameButForWording :: (Data a, Eq a) => a -> a -> Bool
isSameButForWording a b = a == b || concealed a == concealed b


-- | 抹消できる欄に書いてある文字列（欄の順）。空の文字列は値として数えない。
wordingOf :: Data a => a -> [Text]
wordingOf value
    | isText value = []
    | otherwise =
        concat
            ( zipWith
                ($)
                (gmapQ part value)
                (map (Just . T.pack) (constrFields (toConstr value)) <> repeat Nothing)
            )
    where
        part :: Data d => d -> Maybe Text -> [Text]
        part inner = \case
            Just name | Map.member name redactableFields -> written inner
            _ -> wordingOf inner
        written :: Data d => d -> [Text]
        written inner = case cast inner of
            Just text -> [text | not (T.null text)]
            Nothing -> concat (gmapQ written inner)


-- | 抹消できる欄の文字列を、同じ印に替えた値。空の文字列は値として数えないので、そのまま残す。
concealed :: Data a => a -> a
concealed value
    | isText value = value
    | otherwise = evalState (gmapM part value) (map T.pack (constrFields (toConstr value)))
    where
        part :: Data d => d -> State [Text] d
        part inner = state \case
            name : names | Map.member name redactableFields -> (marked inner, names)
            names -> (concealed inner, drop 1 names)


marked :: Data a => a -> a
marked value
    | isText value = fromMaybe value (cast . mark =<< cast value)
    | otherwise = gmapT marked value
    where
        mark text = if T.null text then text else "…" :: Text


isText :: Data a => a -> Bool
isText value = isJust (cast value :: Maybe Text)
