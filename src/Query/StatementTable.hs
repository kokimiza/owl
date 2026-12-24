{- | 読み取りモデル：確定していない報告の表（@owl report tb|bs|pl@、設計書 6.12・11.2）。

確定する報告と同じ計算（'Domain.Reporting.report'）を使い、期間に適用した方針を根拠として添える。
-}
module Query.StatementTable
    ( StatementRow (..)
    , statementTable
    )
where

import Data.Text (Text)

import Domain.Book
import Domain.Book.Context (bookPoliciesDuring)
import Domain.Period.FiscalYear (findFirstDay)
import Domain.Reporting
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (PolicyRef)
import Domain.Shared.Money (minor)


-- | 表の一行。深さは科目の階層。
data StatementRow = StatementRow {
    statementDepth :: Int
    , statementKey :: Text
    , statementLabel :: Text
    , statementDebit :: Integer
    , statementCredit :: Integer
    , statementAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 表の行と、期間に適用した方針。帳簿に記録がなければ、時点が定まらないので失敗とする。
statementTable
    :: ReportKind
    -> ReportRange
    -> ReportBasis
    -> BookState
    -> Either ReportError ([StatementRow], [PolicyRef])
statementTable kind range basis state = case bookHead state of
    Nothing -> Left InvalidReportRange
    Just base ->
        (\s -> (concatMap (rowsOf 0) (statementFigures s), policies))
            <$> report
                (ReportContext (bookChart state) (bookLedger state) (bookYears state) base policies)
                (ReportSpec kind range basis base currentSpecificationVersion)
    where
        policies = maybe [] (`bookPoliciesDuring` state) case range of
            During covered -> Just covered
            AsOfDay end -> findFirstDay (bookYears state) >>= (`mkDateRange` end)
        rowsOf depth f =
            StatementRow
                depth
                (figureKey f)
                (figureLabel f)
                (minor (figureDebit f))
                (minor (figureCredit f))
                (minor (figureAmount f))
                : concatMap (rowsOf (depth + 1)) (figureChildren f)
