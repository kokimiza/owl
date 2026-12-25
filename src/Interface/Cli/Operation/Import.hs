-- | 明細の取込の構文。
module Interface.Cli.Operation.Import
    ( importOperation
    )
where

import Control.Monad (guard)
import Data.Functor ((<&>))
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileRequest (..))
import Domain.Ingestion
    ( AmountColumns (..)
    , AmountFormat (..)
    , Column (..)
    , DateFormat (..)
    , Encoding (..)
    , NegativeFormat (..)
    , ProfileInput (..)
    )
import Interface.Cli.Args
import Interface.Cli.Operation.Type


{- | @owl import <FILE> --profile <NAME[\@版]> --account <CODE> [--from D --to D]@（FR-IMP-001）と
@owl import profile <NAME> --date <COL> [--date-format ymd-slash|ymd-hyphen] (--amount <COL> | --in <COL> --out <COL>)
--description <COL>… [--counterparty|--reference|--balance <COL>] [--encoding utf-8|cp932] [--delimiter <C>]
[--header-rows <N>] [--plain-amounts] [--negative minus|triangle|parentheses]@（FR-IMP-002）。
列は見出しの名前、または 1 から数えた列の番号。
-}
importOperation :: [String] -> Maybe (FilePath, Operation)
importOperation = \case
    "profile" : rest -> do
        (book, a) <-
            parsed
                ["--plain-amounts"]
                ["--description"]
                [ "--date"
                , "--date-format"
                , "--amount"
                , "--in"
                , "--out"
                , "--counterparty"
                , "--reference"
                , "--balance"
                , "--encoding"
                , "--delimiter"
                , "--header-rows"
                , "--negative"
                ]
                rest
        let
            column name = columnOf <$> lookup name (valued a)
            choice :: String -> x -> [(String, x)] -> Maybe x
            choice name fallback table = maybe (Just fallback) (`lookup` table) (lookup name (valued a))
        name <- case positional a of
            [n] -> Just (T.pack n)
            _ -> Nothing
        date <- column "--date"
        dateFormat <- choice "--date-format" YmdSlash [("ymd-slash", YmdSlash), ("ymd-hyphen", YmdHyphen)]
        amount <- case (column "--amount", column "--in", column "--out") of
            (Just signed, Nothing, Nothing) -> Just (Signed signed)
            (Nothing, Just incoming, Just outgoing) -> Just (InOut incoming outgoing)
            _ -> Nothing
        encoding <- choice "--encoding" Utf8 [("utf-8", Utf8), ("cp932", Cp932)]
        delimiter <- case lookup "--delimiter" (valued a) of
            Nothing -> Just ','
            Just [c] -> Just c
            Just _ -> Nothing
        headerRows <- maybe (Just 1) readMaybe (lookup "--header-rows" (valued a))
        negative <-
            choice "--negative" Minus [("minus", Minus), ("triangle", Triangle), ("parentheses", Parentheses)]
        let
            descriptions = map (columnOf . T.unpack) (many "--description" a)
        guard (not (null descriptions))
        pure
            ( book
            , OnIngestion . DefineImportProfileOp . DefineImportProfileRequest name $
                ProfileInput {
                    profileEncoding = encoding
                    , profileDelimiter = delimiter
                    , profileHeaderRows = headerRows
                    , profileDate = (date, dateFormat)
                    , profileAmount = amount
                    , profileAmountFormat = AmountFormat (not (flag "--plain-amounts" a)) negative
                    , profileDescription = descriptions
                    , profileCounterparty = column "--counterparty"
                    , profileReference = column "--reference"
                    , profileBalance = column "--balance"
                    }
            )
    args -> do
        (book, a) <- parsed [] [] ["--profile", "--account", "--from", "--to"] args
        file <- case positional a of
            [f] -> Just f
            _ -> Nothing
        coverage <- case (lookup "--from" (valued a), lookup "--to" (valued a)) of
            (Nothing, Nothing) -> Just Nothing
            (Just _, Just _) -> Just <$> ((,) <$> day "--from" a <*> day "--to" a)
            _ -> Nothing
        ImportStatementOp file <$> required "--profile" a <*> required "--account" a <*> pure coverage
            <&> (book,)
    where
        columnOf v = maybe (Named (T.pack v)) Numbered (readMaybe v)
