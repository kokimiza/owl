{- | コントローラー：新しい帳簿の復旧コードの確認（9.8.5）。示した 24 語のうち、尋ねた場所の 2 語を打ち直してもらい、
書き留めたことを確かめる。確かめるまで鍵を作らない。
-}
module Interface.Controller.Book.Recovery
    ( RecoveryField (..)
    , recoveryFields
    , recoveryConfirmed
    )
where

import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.OpenBook (RecoveryCheck, RecoveryCode, isConfirmedBy)
import Interface.Controller.Form (Form)


data RecoveryField = FirstWord | SecondWord
    deriving stock (Bounded, Enum, Eq, Ord, Show)


recoveryFields :: [(RecoveryField, Text)]
recoveryFields = [(f, mempty) | f <- [minBound .. maxBound]]


-- | 打ち直した 2 語が、尋ねた場所の語に一致するか（前後の空白は除く）。
recoveryConfirmed :: RecoveryCheck -> RecoveryCode -> Form RecoveryField -> Bool
recoveryConfirmed check code form = isConfirmedBy check code (entered FirstWord) (entered SecondWord)
    where
        entered field = TE.encodeUtf8 (T.strip (Map.findWithDefault mempty field form))
