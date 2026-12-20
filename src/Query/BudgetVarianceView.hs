{- | 予算と実績の差異（設計書 6.24.5、FR-MGT-005）。

金額は通常残高側を正とする（収益は貸方、費用・資産は借方が正）。
予算セルも同じ約束で読む。差異は実績−予算、差異率は差異／予算、
達成率は実績／予算で、予算が0の行では比率を作らない。差異の
好ましさは区分で決める（収益は増が好ましく、費用は増が好ましく
ない）。全体の達成率は符号付き単純合計では作らず、区分別に集計する。

実績は確定仕訳（任意で下書きも）の明細を、勘定科目 × 期間（年月）×
分析軸の割当で集計する。税区分は予算セルの割当に含めない。予算に
ないセルの実績も予算0の行として漏らさない。累計・残予算・着地
見込み（累計実績＋残期間の予算）・前年同月の実績を併せて持つ。
-}
module Query.BudgetVarianceView
    ( BudgetVarianceView (..)
    , BudgetVarianceRow (..)
    , BudgetCategoryTotal (..)
    , VarianceFavorability (..)
    , budgetVarianceView
    , categoryTotals
    , favorabilityOf
    , normalSideAmount
    , stripTaxTag
    )
where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger, bookManagement, bookOffices)
import Domain.Book.Account
    ( AccountType (..)
    , Side (..)
    , accountType
    , code
    , deriveNormalSide
    , findAccount
    , name
    )
import Domain.Ledger.JournalEntry
    ( JournalLine
    , accountingDate
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    )
import Domain.Management
    ( BudgetCellKey (..)
    , BudgetEdition (..)
    , budgetEditions
    , budgetFiscalYear
    , departmentContent
    , departmentName
    , dimensionName
    , dimensionValues
    , effectiveTags
    , findBudget
    , findDepartment
    , findDimension
    , valueName
    )
import Domain.Management.Tags
    ( BudgetId
    , DepartmentId
    , LineTags (..)
    , mkPeriodKey
    , periodKeyMonth
    , periodKeyOfDay
    , periodKeyYear
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Money (minor, toMoney)


-- | 差異の好ましさ。区分で向きが決まらないものは中立とする。
data VarianceFavorability
    = FavorableVariance
    | UnfavorableVariance
    | OnBudgetVariance
    | NeutralVariance
    deriving stock (Eq, Ord, Show)


favorabilityOf :: Maybe AccountType -> Integer -> VarianceFavorability
favorabilityOf accountType' variance
    | variance == 0 = OnBudgetVariance
    | otherwise = case accountType' of
        Just Income
            | variance > 0 -> FavorableVariance
            | otherwise -> UnfavorableVariance
        Just Expense
            | variance < 0 -> FavorableVariance
            | otherwise -> UnfavorableVariance
        _ -> NeutralVariance


data BudgetVarianceRow = BudgetVarianceRow {
    bvrCell :: BudgetCellKey
    , bvrAccountCode :: Text
    , bvrAccountName :: Text
    , bvrAccountType :: Maybe AccountType
    , bvrNormalSide :: Side
    , bvrDepartmentId :: Maybe DepartmentId
    , bvrDepartmentName :: Maybe Text
    , bvrOfficeName :: Maybe Text
    , bvrDimensionLabels :: [(Text, Text)]
    -- ^ 分析軸の名前と値の名前（生の割当は出さない）。
    , bvrBudget :: Integer
    , bvrActual :: Integer
    , bvrVariance :: Integer
    , bvrVarianceRatio :: Maybe Rational
    -- ^ 差異／予算。予算が0なら 'Nothing'。
    , bvrAchievementRatio :: Maybe Rational
    -- ^ 実績／予算。予算が0なら 'Nothing'。
    , bvrFavorability :: VarianceFavorability
    , bvrCumulativeBudget :: Integer
    -- ^ 同じ科目・割当の、その期間までの予算累計。
    , bvrCumulativeActual :: Integer
    , bvrRemainingBudget :: Integer
    -- ^ 残予算 = 全期間の予算 − 累計実績。
    , bvrLandingForecast :: Integer
    -- ^ 着地見込み = 累計実績 ＋ 残期間の予算。
    , bvrPriorYearActual :: Integer
    -- ^ 前年同月の実績（なければ0）。
    }
    deriving stock (Eq, Show)


-- | 区分（収益・費用など）ごとの集計。区分を混ぜた合計は作らない。
data BudgetCategoryTotal = BudgetCategoryTotal {
    bctType :: Maybe AccountType
    , bctBudget :: Integer
    , bctActual :: Integer
    , bctVariance :: Integer
    , bctAchievementRatio :: Maybe Rational
    }
    deriving stock (Eq, Show)


data BudgetVarianceView = BudgetVarianceView {
    bvvBudget :: BudgetId
    , bvvFiscalYear :: Text
    , bvvEditionLabel :: Text
    , bvvEditionIndex :: Int
    -- ^ 版の番号（0始まり）。
    , bvvEditionCount :: Int
    , bvvIncludesDrafts :: Bool
    , bvvRows :: [BudgetVarianceRow]
    , bvvCategoryTotals :: [BudgetCategoryTotal]
    }
    deriving stock (Eq, Show)


{- | 予算予実。版は 'Nothing' なら最新の版、'Just' n なら n 番目（0始まり）。
範囲外の版・存在しない予算は 'Nothing'。
-}
budgetVarianceView
    :: BookState
    -> BudgetId
    -> Maybe Int
    -> Bool
    -> Maybe BudgetVarianceView
budgetVarianceView state budgetId editionIndex includeDrafts = do
    budget <- findBudget budgetId management
    (index, edition) <- pickEdition budget editionIndex
    let
        actuals = actualByCell state includeDrafts
        budgetCells = Map.mapKeys stripCellTax (beCells edition)
        -- 予算にないセルの実績は、予算の対象期間の範囲内だけ行にする
        -- （前年同月などの範囲外実績は前年同月欄の材料としてだけ使う）
        budgetPeriods = map bcPeriod (Map.keys budgetCells)
        inBudgetRange cell = case budgetPeriods of
            [] -> True
            periods ->
                minimum periods <= bcPeriod cell
                    && bcPeriod cell <= maximum periods
        cells =
            Map.keys budgetCells
                <> [ c
                   | c <- Map.keys actuals
                   , Map.notMember c budgetCells
                   , inBudgetRange c
                   ]
        baseRows = [baseRow budgetCells actuals cell | cell <- cells]
        rows = sortOn rowOrder (addCumulative actuals baseRows)
    pure
        BudgetVarianceView {
            bvvBudget = budgetId
            , bvvFiscalYear = fiscalYearText (budgetFiscalYear budget)
            , bvvEditionLabel = beLabel edition
            , bvvEditionIndex = index
            , bvvEditionCount = length (editionList budget)
            , bvvIncludesDrafts = includeDrafts
            , bvvRows = rows
            , bvvCategoryTotals = categoryTotals rows
            }
    where
        management = bookManagement state
        editionList budget = case budgetEditions budget of
            e :| es -> e : es
        pickEdition budget = \case
            Nothing ->
                let
                    editions = editionList budget
                in
                    Just (length editions - 1, last editions)
            Just n
                | n < 0 -> Nothing
                | otherwise -> case drop n (editionList budget) of
                    e : _ -> Just (n, e)
                    [] -> Nothing
        fiscalYearText (FiscalYearId text) = text
        stripCellTax cell = cell {bcTags = stripTaxTag (bcTags cell)}
        rowOrder row =
            ( bcPeriod (bvrCell row)
            , bvrAccountCode row
            , bvrDepartmentName row
            )
        baseRow budgetCells actuals cell =
            let
                account = findAccount (bcAccount cell) (bookChart state)
                budgetAmount = maybe 0 minor (Map.lookup cell budgetCells)
                actualAmount = Map.findWithDefault 0 cell actuals
                variance = actualAmount - budgetAmount
                type' = accountType <$> account
                tags = bcTags cell
            in
                BudgetVarianceRow {
                    bvrCell = cell
                    , bvrAccountCode = maybe mempty code account
                    , bvrAccountName = maybe mempty name account
                    , bvrAccountType = type'
                    , bvrNormalSide = maybe Debit deriveNormalSide account
                    , bvrDepartmentId = tagDepartment tags
                    , bvrDepartmentName =
                        departmentName . departmentContent
                            <$> (tagDepartment tags >>= flip findDepartment management)
                    , bvrOfficeName =
                        officeName . officeContent
                            <$> (tagOffice tags >>= flip findOffice (bookOffices state))
                    , bvrDimensionLabels = dimensionLabels state tags
                    , bvrBudget = budgetAmount
                    , bvrActual = actualAmount
                    , bvrVariance = variance
                    , bvrVarianceRatio = ratioOf variance budgetAmount
                    , bvrAchievementRatio = ratioOf actualAmount budgetAmount
                    , bvrFavorability = favorabilityOf type' variance
                    , bvrCumulativeBudget = 0
                    , bvrCumulativeActual = 0
                    , bvrRemainingBudget = 0
                    , bvrLandingForecast = 0
                    , bvrPriorYearActual =
                        Map.findWithDefault
                            0
                            cell {bcPeriod = priorYear (bcPeriod cell)}
                            actuals
                    }
        ratioOf numerator denominator
            | denominator == 0 = Nothing
            | otherwise =
                Just (fromInteger numerator / fromInteger denominator)
        priorYear period =
            maybe period id $
                mkPeriodKey (periodKeyYear period - 1) (periodKeyMonth period)


-- | 同じ科目・割当の中で期間順に累計し、残予算と着地見込みを埋める。
addCumulative
    :: Map BudgetCellKey Integer -> [BudgetVarianceRow] -> [BudgetVarianceRow]
addCumulative _ rows = concatMap fillGroup (Map.elems grouped)
    where
        grouped =
            Map.fromListWith
                (<>)
                [ ((bcAccount (bvrCell row), bcTags (bvrCell row)), [row])
                | row <- rows
                ]
        fillGroup group =
            let
                ordered = sortOn (bcPeriod . bvrCell) group
                totalBudget = sum (map bvrBudget ordered)
                cumulative =
                    scanl1
                        ( \(budgetSum, actualSum) (budget', actual') ->
                            (budgetSum + budget', actualSum + actual')
                        )
                        [(bvrBudget row, bvrActual row) | row <- ordered]
            in
                [ row {
                    bvrCumulativeBudget = cumulativeBudget
                    , bvrCumulativeActual = cumulativeActual
                    , bvrRemainingBudget = totalBudget - cumulativeActual
                    , bvrLandingForecast =
                        cumulativeActual + (totalBudget - cumulativeBudget)
                    }
                | (row, (cumulativeBudget, cumulativeActual)) <-
                    zip ordered cumulative
                ]


categoryTotals :: [BudgetVarianceRow] -> [BudgetCategoryTotal]
categoryTotals rows =
    [ BudgetCategoryTotal {
        bctType = type'
        , bctBudget = budgetSum
        , bctActual = actualSum
        , bctVariance = actualSum - budgetSum
        , bctAchievementRatio =
            if budgetSum == 0
                then Nothing
                else Just (fromInteger actualSum / fromInteger budgetSum)
        }
    | (type', group) <- Map.toList grouped
    , let
        budgetSum = sum (map bvrBudget group)
        actualSum = sum (map bvrActual group)
    ]
    where
        grouped =
            Map.fromListWith
                (<>)
                [(bvrAccountType row, [row]) | row <- rows]


-- | 税区分は予算・配賦の割当に含めない。
stripTaxTag :: LineTags -> LineTags
stripTaxTag tags = tags {tagTax = Nothing}


dimensionLabels :: BookState -> LineTags -> [(Text, Text)]
dimensionLabels state tags =
    [ (dimensionName dimension, valueName value)
    | (dimensionId, valueId) <- Map.toList (tagCustom tags)
    , Just dimension <- [findDimension dimensionId (bookManagement state)]
    , Just value <- [Map.lookup valueId (dimensionValues dimension)]
    ]


{- | 明細の金額を通常残高側を正として読む。
科目が分からなければ借方を正とする。
-}
normalSideAmount :: BookState -> JournalLine -> Integer
normalSideAmount state line =
    let
        amount = minor (toMoney (lineAmount line))
        normalSide =
            maybe Debit deriveNormalSide (findAccount (lineAccount line) (bookChart state))
    in
        if lineSide line == normalSide then amount else negate amount


actualByCell :: BookState -> Bool -> Map BudgetCellKey Integer
actualByCell state includeDrafts =
    Map.fromListWith
        (+)
        [ ( BudgetCellKey
                (lineAccount line)
                (periodKeyOfDay (accountingDate entry))
                (stripTaxTag (effectiveTags (bookManagement state) entry line))
          , normalSideAmount state line
          )
        | entry <-
            findPostedEntries (bookLedger state)
                <> if includeDrafts then findDraftEntries (bookLedger state) else []
        , line <- journalLines entry
        ]
