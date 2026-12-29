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
    , confirmRecoveryCode
    , askRecoveryCode
    )
where

import Control.Exception (bracket, bracket_)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Text (Text)
import System.IO
    ( hFlush
    , hGetEcho
    , hIsTerminalDevice
    , hSetEcho
    , isEOF
    , stderr
    , stdin
    )

import Data.ByteString.Char8 qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Console.ANSI qualified as ANSI

import Infrastructure.OpenBook
    ( RecoveryCheck
    , RecoveryCode
    , chooseRecoveryCheck
    , displayRecoveryCode
    , isConfirmedBy
    , readRecoveryCode
    )
import Interface.Catalog.Cli.Maintenance
    ( recoveryCannotHideText
    , recoveryCodeUnreadableText
    , recoveryConfirmPromptText
    , recoveryHideText
    , recoveryInputPromptText
    , recoveryRetryText
    , recoveryWriteDownText
    , terminalRequiredInputText
    )
import Interface.Catalog.Language (Language)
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


{- | 復旧コードを書き留めたことの確かめ（9.8.5）。語は端末の別の画面（代替画面）に示し、隠してから尋ねる。
代替画面の中身は、閉じた後のさかのぼり表示にも残らない。
-}
confirmRecoveryCode :: Language -> RecoveryCode -> IO Bool
confirmRecoveryCode lang code = do
    hideable <- ANSI.hNowSupportsANSI stderr
    let
        present
            | hideable =
                bracket_
                    (ANSI.hUseAlternateScreenBuffer stderr >> wipe)
                    (wipe >> ANSI.hUseNormalScreenBuffer stderr)
                    written
            | otherwise = tell (recoveryCannotHideText lang) >> written
        written = do
            tell (recoveryWriteDownText lang)
            displayRecoveryCode stderr code
            tell mempty
            tell (recoveryHideText lang)
            isJust <$> answer
        question check = do
            tell (recoveryConfirmPromptText lang check)
            answer >>= maybe (pure Nothing) (\first -> fmap (first,) <$> answer)
    confirmHidden present question (tell (recoveryRetryText lang) >> isJust <$> answer) code
    where
        -- 代替画面を持たない端末でも、見えている語は消す
        wipe = ANSI.hClearScreen stderr >> ANSI.hSetCursorPosition stderr 0 0 >> hFlush stderr
        tell line = TIO.hPutStrLn stderr line >> hFlush stderr
        answer = do
            ended <- isEOF
            if ended then pure Nothing else Just . TE.encodeUtf8 . T.strip <$> TIO.getLine


-- | 復旧コードを、画面に出さずに端末から読む。読めなければ、その理由の文を返す。
askRecoveryCode :: Language -> IO (Either Text RecoveryCode)
askRecoveryCode lang = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Left (terminalRequiredInputText lang))
        else do
            TIO.hPutStrLn stderr (recoveryInputPromptText lang)
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            pure case readRecoveryCode input of
                Left _reason -> Left (recoveryCodeUnreadableText lang)
                Right code -> Right code
