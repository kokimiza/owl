{- | 費用配賦の説明（設計書 6.24.6、FR-MGT-006）。

配賦額だけでなく、規則名と版・適用期間・配賦元科目と金額・基準の
種類と単位・基準値の出典と測定時点・丸める前の値・端数の配分先・
合計が配賦元に一致すること（MG14）・構成比を示す。配賦先は生の
割当（'LineTags'）ではなく部門・拠点・分析軸の名前で示す。

基準値が帳簿に記録されていない種類（面積・人数・作業時間・任意）は、
記録済みの配賦仕訳があればその金額を示し、なければ金額を作らず
不足を警告する。売上高基準は当月の部門別売上実績から導出し、
出典が帳簿であることを明示する。
-}
module Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , AllocationWarning (..)
    , BasisUnit (..)
    , basisUnitOf
    , allocationReport
    , allocationPreview
    , tagsLabel
    , periodEndDay
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookLedger, bookManagement, bookOffices)
import Domain.Book.Account
    ( AccountType (..)
    , Side (..)
    , accountType
    , code
    , findAccount
    , name
    )
import Domain.Ledger.JournalEntry
    ( Origin (..)
    , accountingDate
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    , origin
    )
import Domain.Management
    ( AllocationLineResult (..)
    , AllocationResult (..)
    , AllocationRule
    , AllocationVersion (..)
    , BasisKind (..)
    , BasisValue (..)
    , allocationId
    , allocationVersionAt
    , allocationVersions
    , calculateAllocation
    , departmentContent
    , departmentName
    , dimensionValues
    , earliestAllocationVersion
    , effectiveTags
    , findDepartment
    , findDimension
    , valueName
    )
import Domain.Management.Tags
    ( AllocationId
    , DepartmentId
    , LineTags (..)
    , PeriodKey
    , periodKeyMonth
    , periodKeyOfDay
    , periodKeyYear
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Shared.Money (minor, toMoney)
import Query.BudgetVarianceView (normalSideAmount, stripTaxTag)


-- | 配賦基準の単位。
data BasisUnit
    = AreaUnit
    | HeadcountUnit
    | YenUnit
    | HourUnit
    | CustomUnit Text
    deriving stock (Eq, Ord, Show)


basisUnitOf :: BasisKind -> BasisUnit
basisUnitOf = \case
    AreaBasis -> AreaUnit
    HeadcountBasis -> HeadcountUnit
    SalesBasis -> YenUnit
    WorkHoursBasis -> HourUnit
    CustomBasis unitName -> CustomUnit unitName


data AllocationWarning
    = -- | 基準値がなく金額を作れない配賦先の名前。
      AllocationBasisMissingWarning [Text]
    | -- | 配賦元の金額が正でない（金額）。
      AllocationSourceNotPositiveWarning Integer
    | -- | 記録済みの配賦仕訳の金額を示している（基準値は不明）。
      AllocationRecordedWarning
    | -- | 基準値を帳簿の実績から導出した。
      AllocationBasisDerivedWarning
    | -- | その期間に有効な版がなく、最も古い版を示している。
      AllocationVersionNotEffectiveWarning
    deriving stock (Eq, Show)


data AllocationRow = AllocationRow {
    alrTargetLabel :: Text
    , alrDepartmentId :: Maybe DepartmentId
    , alrDepartmentName :: Maybe Text
    , alrBasisValue :: Maybe Rational
    , alrBasisSource :: Maybe Text
    -- ^ 基準値の出典。帳簿から導出した場合は 'Nothing' で警告に示す。
    , alrBasisMeasuredOn :: Maybe Day
    , alrExact :: Maybe Rational
    -- ^ 丸める前の配賦額。
    , alrRemainderBonus :: Maybe Bool
    -- ^ 端数の1円が配分されたか。
    , alrAmount :: Maybe Integer
    , alrShare :: Maybe Rational
    -- ^ 構成比（配賦額／配賦元）。
    }
    deriving stock (Eq, Show)


data AllocationReport = AllocationReport {
    alrRuleId :: AllocationId
    , alrRuleName :: Text
    , alrVersionFrom :: Day
    -- ^ 版の適用開始日。
    , alrVersionCount :: Int
    , alrPeriod :: PeriodKey
    , alrSourceAccountCode :: Text
    , alrSourceAccountName :: Text
    , alrSourceLabel :: Text
    -- ^ 配賦元の割当の名前（空なら未割当）。
    , alrSourceAmount :: Integer
    , alrBasisKind :: BasisKind
    , alrBasisUnit :: BasisUnit
    , alrRows :: [AllocationRow]
    , alrTotalAllocated :: Maybe Integer
    , alrBalanced :: Maybe Bool
    -- ^ 合計が配賦元に一致するか（MG14）。金額がなければ 'Nothing'。
    , alrRemainderTargets :: [Text]
    -- ^ 端数の配分先の名前。
    , alrWarnings :: [AllocationWarning]
    }
    deriving stock (Eq, Show)


-- | 割当を名前で示す（部門・拠点・分析軸の値）。何もなければ空。
tagsLabel :: BookState -> LineTags -> Text
tagsLabel state tags =
    T.intercalate
        "・"
        ( [departmentName (departmentContent department) | Just department <- [departmentOf]]
            <> [officeName (officeContent office) | Just office <- [officeOf]]
            <> [ valueName value
               | (dimensionId, valueId) <- Map.toList (tagCustom tags)
               , Just dimension <- [findDimension dimensionId management]
               , Just value <- [Map.lookup valueId (dimensionValues dimension)]
               ]
        )
    where
        management = bookManagement state
        departmentOf = tagDepartment tags >>= flip findDepartment management
        officeOf = tagOffice tags >>= flip findOffice (bookOffices state)


periodEndDay :: PeriodKey -> Day
periodEndDay period =
    fromGregorian
        (periodKeyYear period)
        (periodKeyMonth period)
        (gregorianMonthLength (periodKeyYear period) (periodKeyMonth period))


rowOf
    :: BookState
    -> Integer
    -> LineTags
    -> Maybe BasisValue
    -> Maybe Rational
    -> Maybe Bool
    -> Maybe Integer
    -> AllocationRow
rowOf state sourceAmount target basis exact remainderBonus amount =
    AllocationRow {
        alrTargetLabel = tagsLabel state target
        , alrDepartmentId = tagDepartment target
        , alrDepartmentName =
            departmentName . departmentContent
                <$> (tagDepartment target >>= flip findDepartment (bookManagement state))
        , alrBasisValue = bvValue <$> basis
        , alrBasisSource = bvSource <$> basis
        , alrBasisMeasuredOn = bvMeasuredOn <$> basis
        , alrExact = exact
        , alrRemainderBonus = remainderBonus
        , alrAmount = amount
        , alrShare =
            if sourceAmount == 0
                then Nothing
                else
                    (\value -> fromInteger value / fromInteger sourceAmount)
                        <$> amount
        }


reportOf
    :: BookState
    -> AllocationRule
    -> AllocationVersion
    -> PeriodKey
    -> Integer
    -> [AllocationRow]
    -> [AllocationWarning]
    -> AllocationReport
reportOf state rule version period sourceAmount rows warnings =
    AllocationReport {
        alrRuleId = allocationId rule
        , alrRuleName = avName version
        , alrVersionFrom = avEffectiveFrom version
        , alrVersionCount = Map.size (allocationVersions rule)
        , alrPeriod = period
        , alrSourceAccountCode = maybe mempty code sourceAccount
        , alrSourceAccountName = maybe mempty name sourceAccount
        , alrSourceLabel = tagsLabel state (avSourceTags version)
        , alrSourceAmount = sourceAmount
        , alrBasisKind = avBasis version
        , alrBasisUnit = basisUnitOf (avBasis version)
        , alrRows = rows
        , alrTotalAllocated = total
        , alrBalanced = (== sourceAmount) <$> total
        , alrRemainderTargets =
            [alrTargetLabel row | row <- rows, alrRemainderBonus row == Just True]
        , alrWarnings = warnings
        }
    where
        sourceAccount = findAccount (avSourceAccount version) (bookChart state)
        amounts = [amount | Just amount <- map alrAmount rows]
        total
            | length amounts == length rows && not (null rows) = Just (sum amounts)
            | otherwise = Nothing


{- | 計算済みの配賦結果を、名前と出典を持つ説明にする。
基準値は配賦先で対応付け、見つからなければ出典不明として空にする。
-}
allocationReport
    :: BookState
    -> AllocationRule
    -> AllocationVersion
    -> AllocationResult
    -> [BasisValue]
    -> AllocationReport
allocationReport state rule version result basisValues =
    reportOf state rule version (arPeriod result) (arSourceAmount result) rows []
    where
        rows =
            [ rowOf
                state
                (arSourceAmount result)
                (alTarget line)
                (lookupBasis (alTarget line))
                (Just (alExact line))
                (Just (alRemainderBonus line))
                (Just (alAmount line))
            | line <- arLines result
            ]
        lookupBasis target =
            case filter ((== target) . bvTarget) basisValues of
                basis : _ -> Just basis
                [] -> Nothing


{- | その期間の配賦を帳簿から組み立てる。

記録済みの配賦仕訳があればその金額を、売上高基準なら部門別売上
実績から導出した基準で計算した金額を示す。どちらもなければ
金額を作らず、基準の不足を警告する。
-}
allocationPreview :: BookState -> PeriodKey -> AllocationRule -> AllocationReport
allocationPreview state period rule =
    case recordedAmounts of
        Just (recordedSource, amounts) ->
            reportOf
                state
                rule
                version
                period
                recordedSource
                [ rowOf
                    state
                    recordedSource
                    target
                    Nothing
                    Nothing
                    Nothing
                    (Map.lookup (stripTaxTag target) amounts)
                | target <- targets
                ]
                (versionWarnings <> [AllocationRecordedWarning])
        Nothing
            | sourceAmount < 0 ->
                emptyReport [AllocationSourceNotPositiveWarning sourceAmount]
            | avBasis version == SalesBasis ->
                case calculateAllocation
                    rule
                    (periodEndDay period)
                    period
                    sourceAmount
                    derivedBasis of
                    Right result ->
                        let
                            calculated =
                                allocationReport state rule version result derivedBasis
                        in
                            calculated {
                                alrWarnings =
                                    versionWarnings
                                        <> [AllocationBasisDerivedWarning]
                                        <> [ AllocationSourceNotPositiveWarning sourceAmount
                                           | sourceAmount == 0
                                           ]
                                , alrRows =
                                    [row {alrBasisSource = Nothing} | row <- alrRows calculated]
                                }
                    Left _ -> emptyReport [AllocationBasisMissingWarning targetLabels]
            | otherwise ->
                emptyReport
                    ( [AllocationBasisMissingWarning targetLabels]
                        <> [ AllocationSourceNotPositiveWarning sourceAmount
                           | sourceAmount == 0
                           ]
                    )
    where
        (version, versionWarnings) =
            case allocationVersionAt (periodEndDay period) rule of
                Just effective -> (effective, [])
                Nothing ->
                    ( earliestAllocationVersion rule
                    , [AllocationVersionNotEffectiveWarning]
                    )
        targets = case avTargets version of
            target :| rest -> target : rest
        targetLabels = map (tagsLabel state) targets
        emptyReport warnings =
            reportOf
                state
                rule
                version
                period
                sourceAmount
                [ rowOf state sourceAmount target Nothing Nothing Nothing Nothing
                | target <- targets
                ]
                (versionWarnings <> warnings)
        -- 配賦元の実績（通常残高側を正、税区分は割当に含めない）
        sourceAmount =
            sum
                [ normalSideAmount state line
                | entry <- findPostedEntries (bookLedger state)
                , periodKeyOfDay (accountingDate entry) == period
                , line <- journalLines entry
                , lineAccount line == avSourceAccount version
                , stripTaxTag (effectiveTags (bookManagement state) entry line)
                    == stripTaxTag (avSourceTags version)
                ]
        derivedBasis =
            [ BasisValue target (fromInteger (salesOf target)) mempty (periodEndDay period)
            | target <- targets
            ]
        salesOf target =
            sum
                [ normalSideAmount state line
                | entry <- findPostedEntries (bookLedger state)
                , periodKeyOfDay (accountingDate entry) == period
                , line <- journalLines entry
                , isIncomeLine line
                , stripTaxTag (effectiveTags (bookManagement state) entry line)
                    == stripTaxTag target
                ]
        isIncomeLine line =
            maybe False ((== Income) . accountType) $
                findAccount (lineAccount line) (bookChart state)
        recordedAmounts =
            case [ entry
                 | entry <-
                    findPostedEntries (bookLedger state)
                        <> findDraftEntries (bookLedger state)
                 , origin entry == FromAllocation (allocationId rule) period
                 ] of
                entry : _ ->
                    let
                        amounts =
                            Map.fromListWith
                                (+)
                                [ ( stripTaxTag
                                        (effectiveTags (bookManagement state) entry line)
                                  , minor (toMoney (lineAmount line))
                                  )
                                | line <- journalLines entry
                                , lineSide line == Debit
                                ]
                        source =
                            sum
                                [ minor (toMoney (lineAmount line))
                                | line <- journalLines entry
                                , lineSide line == Credit
                                ]
                    in
                        Just (source, amounts)
                [] -> Nothing
