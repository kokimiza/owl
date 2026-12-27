-- | 試算表、貸借対照表、損益計算書の計算（設計書 6.12）。行ごとの寄与明細も、同じ台帳から計算する（6.12.5）。
module Domain.Reporting.Statement
    ( ReportKind (..)
    , ReportRange (..)
    , rangeIncludes
    , standingRange
    , ReportBasis (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , Statement (..)
    , ReportContext (..)
    , currentSpecificationVersion
    , report
    , breakdown
    , reportLines
    , elementSide
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (Account, AccountType (..), ChartState, Side (..))
import Domain.Ledger.Journal (LedgerState)
import Domain.Period.FiscalYear (FiscalYearState)
import Domain.Reporting.Breakdown (Breakdown, breakdownOf)
import Domain.Reporting.Error
import Domain.Reporting.Figure
import Domain.Shared.DateRange
    ( DateRange
    , containsDay
    , mkDateRange
    )
import Domain.Shared.Id
import Domain.Shared.Money (Currency (JPY), Money (..), functionalMoney, toMoney)

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Year


data ReportKind = TrialBalance | BalanceSheet | IncomeStatement
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportRange = AsOfDay Day | During DateRange deriving stock (Data, Eq, Generic, Ord, Show)


-- | その日までの記録を含む範囲か。
rangeIncludes :: ReportRange -> Day -> Bool
rangeIncludes = \case
    AsOfDay end -> (<= end)
    During range -> containsDay range


{- | @day@ の時点の報告が対象にする範囲。損益計算書は、その日が属する会計年度の初めからその日まで（設計書 6.12.2）。
貸借対照表と試算表は、その日の時点。会計年度の外の日には、年度で区切る報告を作れない。
-}
standingRange :: ReportKind -> Day -> FiscalYearState -> Maybe ReportRange
standingRange kind day years = case kind of
    TrialBalance -> Just (AsOfDay day)
    BalanceSheet -> AsOfDay day <$ year
    IncomeStatement -> During <$> (year >>= \y -> mkDateRange (Year.yearStart y) day)
    where
        year = Year.findFiscalYearOn day years


data ReportBasis = PostedOnly | IncludingDrafts deriving stock (Data, Eq, Generic, Ord, Show)


data ReportSpec = ReportSpec {
    reportKind :: ReportKind
    , reportRange :: ReportRange
    , reportBasis :: ReportBasis
    , reportAt :: Id 'KTx
    , specificationVersion :: Integer
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportStatus = Final | Provisional | IncludesDrafts deriving stock (Data, Eq, Generic, Show)


data Statement = Statement {
    statementStatus :: ReportStatus
    , statementFigures :: [Figure]
    , statementSpec :: ReportSpec
    , statementPolicies :: [PolicyRef]
    , statementLimitations :: [Text]
    , statementCurrency :: Currency
    }
    deriving stock (Data, Eq, Generic, Show)


data ReportContext = ReportContext {
    reportChart :: ChartState
    , reportLedger :: LedgerState
    , reportYears :: FiscalYearState
    , snapshotTransaction :: Id 'KTx
    , snapshotPolicies :: [PolicyRef]
    }


report :: ReportContext -> ReportSpec -> Either ReportError Statement
report context spec = do
    placed <- placedPostings context spec
    let
        postingsAt line = Map.findWithDefault [] line placed
        tree side account extra =
            ( aggregate
                (accountKey account)
                (Account.name account)
                (postingsAt (AccountLine (Account.accountId account)))
                ( map
                    (\child -> tree side child [])
                    (sortOn Account.code (Map.findWithDefault [] (Account.accountId account) childrenByParent))
                    <> extra
                )
                side
            ) {
                figureAccount = Just (Account.accountId account)
                }
        derived line =
            aggregate
                (derivedKey line)
                (derivedLabel line)
                (postingsAt (DerivedLine (derivedKey line)))
                []
                Credit
        extrasOf root = case (reportKind spec, Account.accountType root) of
            (BalanceSheet, Equity) -> [derived RetainedEarnings, derived CurrentProfit]
            _ -> []
        figures =
            [ tree (lineSide (reportKind spec) (Account.accountType root)) root (extrasOf root)
            | root <- roots
            , Account.accountType root `elem` shownTypes (reportKind spec)
            ]
                <> [derived NetProfit | reportKind spec == IncomeStatement]
    pure (Statement status figures spec (snapshotPolicies context) limitations JPY)
    where
        chart = reportChart context
        roots =
            sortOn
                Account.code
                [account | account <- Account.findAllAccounts chart, Account.parent account == Nothing]
        childrenByParent =
            Map.fromListWith
                (<>)
                [ (parent, [account])
                | account <- Account.findAllAccounts chart
                , Just parent <- [Account.parent account]
                ]
        status = case reportBasis spec of PostedOnly -> Provisional; IncludingDrafts -> IncludesDrafts
        accountKey :: Account -> Text
        accountKey account = "account:" <> Account.code account


-- | 行ごとの寄与明細。金額は、行の側を正とする。
breakdown :: ReportContext -> ReportSpec -> Either ReportError Breakdown
breakdown context spec = breakdownOf . Map.mapWithKey (map . signed) <$> placedPostings context spec
    where
        signed line (Posting i side value _) = (i, if side == sideOf line then value else value {minor = negate (minor value)})
        sideOf = \case
            AccountLine account ->
                maybe
                    Debit
                    (lineSide (reportKind spec) . Account.accountType)
                    (Account.findAccount account (reportChart context))
            DerivedLine _ -> Credit


-- | 仕訳明細の、行への寄与に要る部分。
data Posting = Posting LineId Side Money Day


-- | 報告書の範囲の明細を、直接寄与する行に置く。
placedPostings :: ReportContext -> ReportSpec -> Either ReportError (Map ReportLine [Posting])
placedPostings context spec
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion =
        Left (UnsupportedReportVersion (specificationVersion spec))
    | not (null unknown) = Left (ReportUnknownAccounts unknown)
    | otherwise = do
        linesOf <- reportLines (reportKind spec) (reportRange spec) (reportYears context)
        pure $
            Map.fromListWith
                (<>)
                [ (line, [posting])
                | (account, posting@(Posting _ _ _ date)) <- postings
                , Just found <- [Account.findAccount account chart]
                , line <- linesOf found date
                ]
    where
        chart = reportChart context
        entries =
            Journal.findPostedEntries (reportLedger context)
                <> [ entry
                   | reportBasis spec == IncludingDrafts
                   , entry <- Journal.findDraftEntries (reportLedger context)
                   ]
        postings =
            [ ( Journal.lineAccount line
              , Posting
                    (LineId (Journal.entryId entry) (Journal.lineNo line))
                    (Journal.lineSide line)
                    (toMoney (Journal.lineAmount line))
                    (Journal.accountingDate entry)
              )
            | entry <- entries
            , rangeIncludes (reportRange spec) (Journal.accountingDate entry)
            , line <- Journal.journalLines entry
            ]
        unknown =
            [ i
            | i <- Set.toList (Set.fromList (map fst postings))
            , Account.findAccount i chart == Nothing
            ]


-- | その日の、その科目の明細が、直接寄与する行。
reportLines
    :: ReportKind -> ReportRange -> FiscalYearState -> Either ReportError (Account -> Day -> [ReportLine])
reportLines kind range years = placedOn <$> derivedLines
    where
        placedOn derivedOn account date =
            [AccountLine (Account.accountId account) | Account.accountType account `elem` shownTypes kind]
                <> [ DerivedLine (derivedKey line)
                   | Account.isProfitAndLoss (Account.accountType account)
                   , line <- derivedOn date
                   ]
        derivedLines = case (kind, range) of
            (TrialBalance, _) -> Right (const [])
            (IncomeStatement, During _) -> Right (const [NetProfit])
            (BalanceSheet, AsOfDay end) -> case Year.findFiscalYearOn end years of
                Nothing -> Left InvalidReportRange
                Just year -> Right \date -> [if date < Year.yearStart year then RetainedEarnings else CurrentProfit]
            _ -> Left InvalidReportRange


-- | 報告書が科目の行として示す科目の種類。
shownTypes :: ReportKind -> [AccountType]
shownTypes = \case
    TrialBalance -> [minBound ..]
    BalanceSheet -> [Asset, Liability, Equity]
    IncomeStatement -> filter Account.isProfitAndLoss [minBound ..]


-- | 科目の行の、正とする側。
lineSide :: ReportKind -> AccountType -> Side
lineSide = \case
    TrialBalance -> const Debit
    _ -> elementSide


currentSpecificationVersion :: Integer
currentSpecificationVersion = 1


elementSide :: AccountType -> Side
elementSide = \case Asset -> Debit; Expense -> Debit; _ -> Credit


aggregate :: Text -> Text -> [Posting] -> [Figure] -> Side -> Figure
aggregate key label postings children side =
    Figure
        key
        label
        (functionalMoney (if side == Debit then debit - credit else credit - debit))
        (functionalMoney debit)
        (functionalMoney credit)
        children
        Nothing
        []
    where
        debit = total Debit + sum (map (minor . figureDebit) children)
        credit = total Credit + sum (map (minor . figureCredit) children)
        total direction = sum [minor value | Posting _ postingSide value _ <- postings, postingSide == direction]


limitations :: [Text]
limitations =
    [ "IFRS を参照した処理であり、IFRS 準拠の財務諸表ではありません。"
    , "キャッシュ・フロー計算書、資本変動計算書および税務処理は対象外です。"
    , "減損、再評価、構成部分別償却および定額法以外の償却は未対応です。"
    ]
