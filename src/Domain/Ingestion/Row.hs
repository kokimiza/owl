{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 明細の一行の正規化。
module Domain.Ingestion.Row
    ( NormalizedRow (..)
    , RawRow (..)
    , RowIssue (..)
    , RowError (..)
    , normalizeRow
    , usedHeaders
    , isReadingOf
    , isFailureOf
    , parseAmount
    )
where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import GHC.Generics (Generic)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Ingestion.Profile
import Domain.Shared.Money (Money (..), functionalMoney)
import Domain.Shared.Validation


data NormalizedRow = NormalizedRow {
    rowDate :: Day
    , rowAmount :: Money
    , rowDescription :: Text
    , rowCounterparty :: Maybe Text
    , rowReference :: Maybe Text
    , rowBalance :: Maybe Money
    }
    deriving stock (Data, Eq, Generic, Show)


data RawRow = RawRow [Text] | UnreadableRow [Text] Text deriving stock (Data, Eq, Generic, Show)


data RowIssue
    = MissingColumn Column
    | AmbiguousColumn Column
    | InvalidDate {issueCell :: Text}
    | InvalidAmount {issueCell :: Text}
    | InvalidInOut
    | MalformedRow {issueCell :: Text}
    deriving stock (Data, Eq, Generic, Show)


-- | 取り込めなかった行：行番号・原文のセル・理由。
data RowError = RowError {
    rowErrorNumber :: Int
    , rowErrorCells :: [Text]
    , rowErrorIssues :: [RowIssue]
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 見出しのうち、取込プロファイルが列の名前で指すもの。ほかの欄は空にする。

見出しの行には、口座の名義や番号が入っていることがある。読み直すのに要らない文は、記録に残さない。
-}
usedHeaders :: ProfileInput -> [Text] -> [Text]
usedHeaders profile = map \header -> if Named header `elem` columnsOf profile then header else ""


-- | 取込プロファイルが読む列。
columnsOf :: ProfileInput -> [Column]
columnsOf profile =
    fst (profileDate profile)
        : profileDescription profile
            <> amounts
            <> catMaybes [profileCounterparty profile, profileReference profile, profileBalance profile]
    where
        amounts = case profileAmount profile of
            Signed column -> [column]
            InOut credit debit -> [credit, debit]


-- | 列の位置（1 から）。@width@ は、行のセルの数。
locate :: [Text] -> Int -> Column -> Either RowIssue Int
locate headers width column = case column of
    Numbered index -> within index
    Named name -> case [index | (index, header) <- zip [1 ..] headers, header == name] of
        [index] -> within index
        [] -> Left (MissingColumn column)
        _ -> Left (AmbiguousColumn column)
    where
        within index
            | 1 <= index && index <= width = Right index
            | otherwise = Left (MissingColumn column)


{- | 記録された読み取りの結果が、この読み方で得られる形か。セルの中身は見ない（設計書 6.4.3）。

原文は抹消できるので、残っている端末と消した端末で答えが変わらないよう、列の位置と、読む欄の有無だけで確かめる。
-}
isReadingOf :: ProfileInput -> [Text] -> [Text] -> NormalizedRow -> Bool
isReadingOf profile headers raw row =
    all (isRight . locate headers (length raw)) (columnsOf profile)
        && all isFunctional (rowAmount row : toList (rowBalance row))
        && isGivenBy (rowBalance row) (profileBalance profile)
        && isGivenBy (rowCounterparty row) (profileCounterparty profile)
        && isGivenBy (rowReference row) (profileReference profile)
    where
        isFunctional amount = amount == functionalMoney (minor amount)
        isGivenBy :: Maybe a -> Maybe Column -> Bool
        isGivenBy value column = isJust column || null value


-- | 記録された失敗が、この読み方で起きうるか。列の不足は確かめ直し、セルの中身による失敗は記録に従う。
isFailureOf :: ProfileInput -> [Text] -> RowError -> Bool
isFailureOf profile headers (RowError _ raw issues) = not (null issues) && all isPossible issues
    where
        isPossible issue = case issue of
            MissingColumn column -> isIssueWith column issue
            AmbiguousColumn column -> isIssueWith column issue
            _ -> True
        isIssueWith column issue =
            column `elem` columnsOf profile && locate headers (length raw) column == Left issue


normalizeRow :: ProfileInput -> [Text] -> Int -> [Text] -> Either RowError NormalizedRow
normalizeRow profile headers n raw =
    first (RowError n raw) . toEither $
        NormalizedRow
            <$> fromColumn (fst (profileDate profile)) parseDate
            <*> amount
            <*> (T.unwords . filter (not . T.null) <$> traverse cell (profileDescription profile))
            <*> optionalText (profileCounterparty profile)
            <*> optionalText (profileReference profile)
            <*> optional (profileBalance profile) parseMoney
    where
        width = length raw
        cell col = case locate headers width col of
            Left issue -> failure [issue]
            Right index -> ok (foldMap T.strip (take 1 (drop (index - 1) raw)))
        fromColumn :: Column -> (Text -> Validation [RowIssue] a) -> Validation [RowIssue] a
        fromColumn col parse = case toEither (cell col) of
            Left issues -> failure issues
            Right value -> parse value
        optional :: Maybe Column -> (Text -> Validation [RowIssue] a) -> Validation [RowIssue] (Maybe a)
        optional col parse = case col of
            Nothing -> ok Nothing
            Just column -> fromColumn column (\value -> if T.null value then ok Nothing else Just <$> parse value)
        optionalText col = optional col ok
        format = case snd (profileDate profile) of YmdSlash -> "%Y/%m/%d"; YmdHyphen -> "%Y-%m-%d"
        parseDate value =
            maybe
                (failure [InvalidDate value])
                ok
                ( guard (T.length (T.takeWhile isAsciiDigit value) == 4)
                    *> parseTimeM True defaultTimeLocale format (T.unpack value)
                )
        -- 年を 2 桁で書いた明細を、西暦 27 年のような大昔の日付として読まない
        isAsciiDigit c = '0' <= c && c <= '9'
        parseMoney value =
            maybe
                (failure [InvalidAmount value])
                (ok . functionalMoney)
                (parseAmount (profileAmountFormat profile) value)
        amount = case profileAmount profile of
            Signed col -> fromColumn col parseMoney
            InOut credit debit ->
                case toEither ((,) <$> amountOrZero credit <*> amountOrZero debit) of
                    Left issues -> failure issues
                    Right (incoming, outgoing) ->
                        functionalMoney (incoming - outgoing)
                            <$ check (incoming >= 0 && outgoing >= 0 && (incoming == 0 || outgoing == 0)) InvalidInOut
        amountOrZero col = fromColumn col (\value -> if T.null value then ok 0 else minor <$> parseMoney value)


parseAmount :: AmountFormat -> Text -> Maybe Integer
parseAmount (AmountFormat grouped format) raw
    | validGroups = (sign *) <$> readMaybe @Integer (T.unpack (T.concat groups))
    | otherwise = Nothing
    where
        (sign, digits) = case format of
            Minus | Just number <- T.stripPrefix "-" raw -> (-1, number)
            Triangle | Just number <- T.stripPrefix "△" raw -> (-1, number)
            Parentheses | Just number <- T.stripPrefix "(" raw >>= T.stripSuffix ")" -> (-1, number)
            _ -> (1, raw)
        groups = T.splitOn "," digits
        validDigits text = not (T.null text) && T.all (\c -> '0' <= c && c <= '9') text
        validGroups = case groups of
            [part] -> validDigits part
            firstGroup : rest ->
                grouped
                    && validDigits firstGroup
                    && T.length firstGroup <= 3
                    && all (\part -> T.length part == 3 && validDigits part) rest
            [] -> False
