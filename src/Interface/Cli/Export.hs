-- | 外部形式への出力のコマンドの構文（@owl export@、設計書 10.4・6.19.6・6.20.8）。
module Interface.Cli.Export
    ( ExportKindInput (..)
    , ExportAction (..)
    , exportCommand
    )
where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Interface.Cli.Args
import Query.Export (ExportFormat (..), parseAdvisorDocument)


-- | 出力の種類（設計書 10.4）。対象は report の報告 ID と trace の起点で、未解決の文字列。
data ExportKindInput
    = ExportJournal
    | ExportReport
    | ExportTrace
    | ExportAll
    | ExportInspection
    | ExportHledger
    | ExportBeancount
    | ExportAdvisor
    deriving stock (Bounded, Enum, Eq, Show)


data ExportAction = ExportAction {
    exportKind :: ExportKindInput
    , exportTarget :: Maybe Text
    , exportFormat :: ExportFormat
    , exportOut :: Maybe FilePath
    , exportPeriod :: Maybe Text
    , exportFrom :: Maybe Day
    , exportTo :: Maybe Day
    , exportAt :: Maybe Text
    , exportAccount :: Maybe Text
    , exportCounterparty :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | 出力の種類ごとの構文：語・選べる形式（先頭が既定）・対象と絞り込みを取るか。
data ExportSyntax = ExportSyntax {
    syntaxWord :: String
    , syntaxFormats :: NonEmpty ExportFormat
    , syntaxTarget :: Bool
    , syntaxFilters :: [String]
    }


syntaxOf :: ExportKindInput -> ExportSyntax
syntaxOf = \case
    ExportJournal -> ExportSyntax "journal" (ExportCsv :| [ExportJson]) False ["--account", "--counterparty"]
    ExportReport -> ExportSyntax "report" (ExportCsv :| [ExportJson, ExportText]) True ["--account"]
    ExportTrace -> ExportSyntax "trace" (ExportJson :| []) True []
    ExportAll -> ExportSyntax "all" (ExportJson :| []) False ["--account", "--counterparty"]
    ExportInspection -> ExportSyntax "inspection" (ExportJson :| [ExportText]) False []
    ExportHledger -> ExportSyntax "hledger" (ExportHledgerFormat :| []) False []
    ExportBeancount -> ExportSyntax "beancount" (ExportBeancountFormat :| []) False []
    ExportAdvisor -> ExportSyntax "advisor" (ExportJson :| [ExportCsv, ExportText]) True []


formatWords :: [(Text, ExportFormat)]
formatWords =
    [ ("csv", ExportCsv)
    , ("json", ExportJson)
    , ("text", ExportText)
    , ("hledger", ExportHledgerFormat)
    , ("beancount", ExportBeancountFormat)
    ]


exportCommand :: [String] -> Maybe (FilePath, ExportAction)
exportCommand args = do
    (word, rest) <- case args of
        first : others -> Just (first, others)
        [] -> Nothing
    kind <- lookup word [(syntaxWord (syntaxOf k), k) | k <- [minBound .. maxBound]]
    let
        syntax = syntaxOf kind
    (book, a) <-
        parsedFilled
            []
            []
            (["--format", "--out", "--period", "--from", "--to", "--at"] <> syntaxFilters syntax)
            rest
    target <- case positional a of
        [] -> Just Nothing
        [one] | syntaxTarget syntax -> Just (Just (T.pack one))
        _ -> Nothing
    guard (kind /= ExportAdvisor || all (isJust . parseAdvisorDocument) target)
    format <- maybe (Just (NE.head (syntaxFormats syntax))) (`lookup` formatWords) (text "--format" a)
    guard (format `elem` syntaxFormats syntax)
    period <- traverse monthWord (text "--period" a)
    (from, to) <- dayRange "--from" "--to" a
    guard (isNothing period || (isNothing from && isNothing to))
    pure
        ( book
        , ExportAction {
            exportKind = kind
            , exportTarget = target
            , exportFormat = format
            , exportOut = lookup "--out" (valued a)
            , exportPeriod = period
            , exportFrom = from
            , exportTo = to
            , exportAt = text "--at" a
            , exportAccount = text "--account" a
            , exportCounterparty = text "--counterparty" a
            }
        )


-- | @YYYY-MM@ の形の語。
monthWord :: Text -> Maybe Text
monthWord raw = case T.splitOn "-" raw of
    [year, month]
        | T.length year == 4
        , T.length month == 2
        , T.all isDigit (year <> month) -> do
            n <- readMaybe (T.unpack month) :: Maybe Int
            raw <$ guard (1 <= n && n <= 12)
    _ -> Nothing
