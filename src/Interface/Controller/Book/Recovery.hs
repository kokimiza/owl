{- | コントローラー：新しい帳簿の復旧コードの確認（9.8.5）。24 語を示し、隠してから、尋ねた場所の 2 語を
打ち直してもらって、書き留めたことを確かめる。確かめるまで鍵を作らない。

尋ねる場所は、語を隠すときに初めて選ぶ。語が見えている間に場所が分かると、その 2 語だけを控えれば通ってしまう。
-}
module Interface.Controller.Book.Recovery
    ( RecoveryField (..)
    , ShownRecoveryKey (..)
    , recoveryFields
    , recoveryConfirmed
    , confirmHidden
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.OpenBook (RecoveryCheck, RecoveryCode, chooseRecoveryCheck, isConfirmedBy)
import Interface.Controller.Form (Form)


data RecoveryField = FirstWord | SecondWord
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 24 語を示す画面の操作。
data ShownRecoveryKey = HideRecovery | LeaveRecovery
    deriving stock (Bounded, Enum, Eq, Ord, Show)


recoveryFields :: [(RecoveryField, Text)]
recoveryFields = [(f, mempty) | f <- [minBound .. maxBound]]


-- | 打ち直した 2 語が、尋ねた場所の語に一致するか（前後の空白は除く）。
recoveryConfirmed :: RecoveryCheck -> RecoveryCode -> Form RecoveryField -> Bool
recoveryConfirmed check code form = isConfirmedBy check code (entered FirstWord) (entered SecondWord)
    where
        entered field = TE.encodeUtf8 (T.strip (Map.findWithDefault mempty field form))


{- | 語を示して隠し（@present@）、場所を選んで尋ねる（@ask@）。違えば知らせて（@retry@）、語を示すところから、
別に選んだ場所でやり直す。どこかで入力が終わったら（'False'・'Nothing'）、確かめられなかったものとして 'False' を返す。
-}
confirmHidden
    :: IO Bool
    -> (RecoveryCheck -> IO (Maybe (ByteString, ByteString)))
    -> IO Bool
    -> RecoveryCode
    -> IO Bool
confirmHidden present ask retry code = present `andThen` question
    where
        question = do
            check <- chooseRecoveryCheck code
            ask check >>= \case
                Nothing -> pure False
                Just (first, second)
                    | isConfirmedBy check code first second -> pure True
                    | otherwise -> retry `andThen` confirmHidden present ask retry code
        continued `andThen` next = continued >>= \ok -> if ok then next else pure False
