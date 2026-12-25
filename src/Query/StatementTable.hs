{- | 読み取りモデル：確定していない報告の表（@owl report tb|bs|pl@、設計書 6.12・11.2）。

確定する報告と同じ計算（'Domain.Reporting.report'）を使い、期間に適用した方針を根拠として添える。
-}
module Query.StatementTable
    ( StatementRow (..)
    , statementTable
    , StandingStatement (..)
    , standingStatement
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book
import Domain.Book.Account (AccountId)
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
    , statementAccount :: Maybe AccountId
    -- ^ 科目の行なら科目。導出した行（繰越利益など）は 'Nothing'
    }
    deriving stock (Eq, Show)


-- | ある日の時点の報告の表と、その範囲。
data StandingStatement = StandingStatement {
    standingStatementRange :: ReportRange
    , standingStatementRows :: [StatementRow]
    -- ^ 金額のある行と、最上位の行
    }
    deriving stock (Eq, Show)


-- | @day@ の時点の、確定済みの仕訳による報告。会計年度の外の日なら 'Nothing'。
standingStatement :: ReportKind -> Day -> BookState -> Maybe StandingStatement
standingStatement kind day state = do
    range <- standingRange kind day (bookYears state)
    (rows, _) <- either (const Nothing) Just (statementTable kind range PostedOnly state)
    pure (StandingStatement range (filter isShown rows))
    where
        isShown row =
            statementDepth row == 0
                || statementDebit row /= 0
                || statementCredit row /= 0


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
                (figureAccount f)
                : concatMap (rowsOf (depth + 1)) (figureChildren f)
