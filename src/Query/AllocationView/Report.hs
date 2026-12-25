-- | 配賦の説明の値（設計書 6.24.6、FR-MGT-006）。
module Query.AllocationView.Report
    ( BasisUnit (..)
    , basisUnitOf
    , AllocationWarning (..)
    , AllocationRow (..)
    , AllocationReport (..)
    , tagsLabel
    , rowOf
    , reportOf
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookManagement, bookOffices)
import Domain.Book.Account (code, findAccount, name)
import Domain.Management
    ( AllocationRule
    , AllocationVersion (..)
    , BasisKind (..)
    , BasisValue (..)
    , allocationId
    , allocationVersions
    , departmentContent
    , departmentName
    , dimensionValues
    , findDepartment
    , findDimension
    , valueName
    )
import Domain.Management.Tags (AllocationId, DepartmentId, LineTags (..), PeriodKey)
import Domain.Master.Office (findOffice, officeContent, officeName)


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
