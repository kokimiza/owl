-- | 試算表、貸借対照表、損益計算書の計算（設計書 6.12）。数値は表示行ごとに寄与明細を持つ。
module Domain.Reporting.Statement
    ( ReportKind (..)
    , ReportRange (..)
    , rangeIncludes
    , standingRange
    , ReportBasis (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , Figure (..)
    , allContributions
    , figureWithDescendants
    , DerivedLine (..)
    , derivedKey
    , derivedLineOf
    , Statement (..)
    , ReportContext (..)
    , currentSpecificationVersion
    , report
    , elementSide
    )
where

import Data.Data (Data)
import Data.List (find, sort, sortOn)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Account, AccountId, AccountType (..), ChartState, Side (..))
import Domain.Decision (DecisionId)
import Domain.Ledger.Journal (LedgerState)
import Domain.Period.FiscalYear (FiscalYearState)
import Domain.Reporting.Contributions
import Domain.Reporting.Error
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


data Figure = Figure {
    figureKey :: Text
    , figureLabel :: Text
    , figureAmount :: Money
    , figureDebit :: Money
    , figureCredit :: Money
    , figureChildren :: [Figure]
    , figureContributions :: Contributions
    -- ^ この行に直接寄与した明細（子の行の分は含めない）。子を含めたすべては 'allContributions'。
    , figureAccount :: Maybe AccountId
    -- ^ 科目の行なら科目。導出した行（繰越利益など）は Nothing。
    , figureEffects :: [(DecisionId, Money)]
    -- ^ 修正再表示・遡及適用で加えた期間別影響額（6.17.8）。表示行の側に揃えた符号。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 科目ではなく、損益の集計から導く行。
data DerivedLine
    = -- | 損益計算書の当期純損益
      NetProfit
    | -- | 貸借対照表の、期首までの利益
      RetainedEarnings
    | -- | 貸借対照表の、当期の利益
      CurrentProfit
    deriving stock (Bounded, Enum, Eq, Show)


derivedKey :: DerivedLine -> Text
derivedKey = \case
    NetProfit -> "net-profit"
    RetainedEarnings -> "retained-earnings"
    CurrentProfit -> "current-profit"


-- | 確定した報告書に残す名前。報告書の要約（ハッシュ）に入るので変えない。画面での名前は表示の側が決める。
derivedLabel :: DerivedLine -> Text
derivedLabel = \case
    NetProfit -> "当期純損益"
    RetainedEarnings -> "繰越利益（導出）"
    CurrentProfit -> "当期純損益"


-- | 行の鍵が、導いた行のものなら、その種類。科目の行は 'Nothing'。
derivedLineOf :: Text -> Maybe DerivedLine
derivedLineOf key = find ((== key) . derivedKey) [minBound .. maxBound]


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
report context spec
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion =
        Left (UnsupportedReportVersion (specificationVersion spec))
    | not (null unknown) = Left (ReportUnknownAccounts unknown)
    | otherwise =
        (\figures -> Statement status figures spec (snapshotPolicies context) limitations JPY)
            <$> figuresFor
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
        entries =
            Journal.findPostedEntries (reportLedger context)
                <> [ entry
                   | reportBasis spec == IncludingDrafts
                   , entry <- Journal.findDraftEntries (reportLedger context)
                   ]
        postings =
            [ ( Journal.lineAccount line
              ,
                  ( LineId (Journal.entryId entry) (Journal.lineNo line)
                  , Journal.lineSide line
                  , toMoney (Journal.lineAmount line)
                  , Journal.accountingDate entry
                  )
              )
            | entry <- entries
            , rangeIncludes (reportRange spec) (Journal.accountingDate entry)
            , line <- Journal.journalLines entry
            ]
        byAccount = Map.fromListWith (<>) [(i, [posting]) | (i, posting) <- postings]
        unknown = [i | i <- Map.keys byAccount, Account.findAccount i chart == Nothing]
        tree side account extra =
            ( aggregate
                (accountKey account)
                (Account.name account)
                side
                (Map.findWithDefault [] (Account.accountId account) byAccount)
                ( map
                    (\child -> tree side child [])
                    (sortOn Account.code (Map.findWithDefault [] (Account.accountId account) childrenByParent))
                    <> extra
                )
            ) {
                figureAccount = Just (Account.accountId account)
                }
        figuresFor = case (reportKind spec, reportRange spec) of
            (TrialBalance, _) -> Right [tree Debit root [] | root <- roots]
            (IncomeStatement, During _) ->
                Right
                    ( [ tree (elementSide (Account.accountType root)) root []
                      | root <- roots
                      , Account.isProfitAndLoss (Account.accountType root)
                      ]
                        <> [derived NetProfit Credit (profitPostings (const True)) []]
                    )
            (BalanceSheet, AsOfDay end) -> case Year.findFiscalYearOn end (reportYears context) of
                Nothing -> Left InvalidReportRange
                Just year ->
                    Right
                        [ tree
                            (elementSide kind)
                            root
                            [ figure
                            | kind == Equity
                            , figure <-
                                [ derived RetainedEarnings Credit (profitPostings (< Year.yearStart year)) []
                                , derived CurrentProfit Credit (profitPostings (>= Year.yearStart year)) []
                                ]
                            ]
                        | root <- roots
                        , let
                            kind = Account.accountType root
                        , kind `elem` [Asset, Liability, Equity]
                        ]
            _ -> Left InvalidReportRange
        derived line = aggregate (derivedKey line) (derivedLabel line)
        profitPostings within =
            [ posting
            | (i, posting@(_, _, _, date)) <- postings
            , within date
            , Just account <- [Account.findAccount i chart]
            , Account.isProfitAndLoss (Account.accountType account)
            ]
        accountKey :: Account -> Text
        accountKey account = "account:" <> Account.code account


currentSpecificationVersion :: Integer
currentSpecificationVersion = 1


elementSide :: AccountType -> Side
elementSide = \case Asset -> Debit; Expense -> Debit; _ -> Credit


aggregate :: Text -> Text -> Side -> [(LineId, Side, Money, Day)] -> [Figure] -> Figure
aggregate key label side postings children =
    Figure
        key
        label
        (functionalMoney (sum (map (minor . snd) contributions) + sum (map (minor . figureAmount) children)))
        (functionalMoney (total Debit + sum (map (minor . figureDebit) children)))
        (functionalMoney (total Credit + sum (map (minor . figureCredit) children)))
        children
        (packContributions contributions)
        Nothing
        []
    where
        total direction = sum [minor value | (_, postingSide, value, _) <- postings, postingSide == direction]
        -- 子の行の明細は子が持つ（親に重ねて持たない。報告書の大きさを階層の深さ倍にしないため、設計書 6.12）
        contributions =
            sort
                [ (line, value {minor = if side == postingSide then minor value else negate (minor value)})
                | (line, postingSide, value, _) <- postings
                ]


-- | 表示行と、その子孫の行（親を子より先に並べる）。
figureWithDescendants :: Figure -> [Figure]
figureWithDescendants figure = figure : concatMap figureWithDescendants (figureChildren figure)


-- | 表示行と、その子孫の行に寄与したすべての明細。
allContributions :: Figure -> [(LineId, Money)]
allContributions figure = sort (concatMap (contributionList . figureContributions) (figureWithDescendants figure))


limitations :: [Text]
limitations =
    [ "IFRS を参照した処理であり、IFRS 準拠の財務諸表ではありません。"
    , "キャッシュ・フロー計算書、資本変動計算書および税務処理は対象外です。"
    , "減損、再評価、構成部分別償却および定額法以外の償却は未対応です。"
    ]
