{- | 相手方の返済予定表のファイルを読む（FR-SCH-003、設計書 6.34.7）。

見出しは @payment,due,principal,interest,balance@ の一行だけで、続きを一行に一回ずつ書く。金額は桁区切りを
付けてもよく、残高は空でよい。読めない行を黙って飛ばさず、行の番号を示して全体を断る。
-}
module Infrastructure.StatedSchedule
    ( StatedScheduleError (..)
    , loadStatedSchedule
    )
where

import Control.Exception (IOException, try)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Text.Read (readMaybe)

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Csv qualified as Csv
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Application.Port.Contract.StateCounterpartySchedule (StatedPaymentInput (..))
import Domain.Shared.Text (isBlank)


data StatedScheduleError
    = -- | 開けない・UTF-8 でない・区切りが壊れている
      StatedScheduleUnreadable
    | StatedScheduleHeader
    | -- | 読めない行の番号（見出しが 1）
      StatedScheduleRow Int
    | StatedScheduleEmpty
    deriving stock (Eq, Show)


loadStatedSchedule :: FilePath -> IO (Either StatedScheduleError (NonEmpty StatedPaymentInput))
loadStatedSchedule file = either unreadable parseStatedSchedule <$> try (BS.readFile file)
    where
        unreadable :: IOException -> Either StatedScheduleError a
        unreadable _ = Left StatedScheduleUnreadable


parseStatedSchedule :: BS.ByteString -> Either StatedScheduleError (NonEmpty StatedPaymentInput)
parseStatedSchedule bytes = do
    contents <- either (const (Left StatedScheduleUnreadable)) Right (Utf8.decodeUtf8' bytes)
    rows <-
        either (const (Left StatedScheduleUnreadable)) (Right . toList) $
            Csv.decode Csv.NoHeader (BL.fromStrict (TE.encodeUtf8 (T.dropWhile (== '\xFEFF') contents)))
    case rows of
        header : body
            | map (T.toLower . T.strip) header == columns -> do
                payments <-
                    traverse (\(n, row) -> maybe (Left (StatedScheduleRow n)) Right (paymentOf row)) (zip [2 ..] body)
                maybe (Left StatedScheduleEmpty) Right (nonEmpty payments)
        _ -> Left StatedScheduleHeader
    where
        columns = ["payment", "due", "principal", "interest", "balance"]


paymentOf :: [Text] -> Maybe StatedPaymentInput
paymentOf = \case
    [number, due, principal, interest, balance] ->
        StatedPaymentInput
            <$> readMaybe (word number)
            <*> iso8601ParseM (word due)
            <*> amount principal
            <*> amount interest
            <*> (if isBlank balance then Just Nothing else Just <$> amount balance)
    _ -> Nothing
    where
        word = T.unpack . T.strip
        amount = readMaybe . T.unpack . T.filter (/= ',') . T.strip
