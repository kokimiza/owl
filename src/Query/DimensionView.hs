{- | 読み取りモデル：分析軸・部門・拠点ごとの集計（設計書 6.24.1・6.24.2、MG1・MG8）。

集計は保存せず、確定仕訳と現在の割当（再分類を含む）から導出する。
過去の時点の集計は、その時点まで再生した状態を渡すことで当時の割当になる。
合計は未割当を含めて勘定科目の残高と一致し、一致しない集計は
'dvReconciles' が 'False' になる（表示側は出さない）。
-}
module Query.DimensionView
    ( AxisKey (..)
    , DimensionView (..)
    , axisKeyOf
    , dimensionView
    , dimensionViewForAccount
    , HierarchyChoice (..)
    , DepartmentView (..)
    , departmentRollupView
    , OfficeDepartmentView (..)
    , officeDepartmentView
    )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId)
import Domain.Ledger.JournalEntry
    ( JournalLine
    , LedgerState
    , accountingDate
    , entryId
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineNo
    , signedAmount
    )
import Domain.Management
    ( ManagementState
    , TagReassignment
    , departmentAncestors
    , departmentId
    , effectiveTags
    , findAllDepartments
    , hierarchyAt
    , tagHistory
    )
import Domain.Management.Tags
import Domain.Master.Office (OfficeId)
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id (LineId (..))


data AxisKey
    = UnassignedKey
    | OfficeKey OfficeId
    | DepartmentKey DepartmentId
    | CustomKey DimensionId DimensionValueId
    deriving stock (Eq, Ord, Show)


data DimensionView = DimensionView {
    dvAxis :: Axis
    , dvRows :: [(AxisKey, Integer, [LineId])]
    , dvTotal :: Integer
    , dvLedgerTotal :: Integer
    , dvReconciles :: Bool
    , dvHistory :: [TagReassignment]
    }
    deriving stock (Eq, Show)


-- | 全科目の軸別集計。
dimensionView :: ManagementState -> LedgerState -> DateRange -> Axis -> DimensionView
dimensionView state ledger range axis =
    buildView state ledger range axis Nothing


-- | 一科目の軸別集計（MG1 の照合はこの科目の残高と行う）。
dimensionViewForAccount
    :: ManagementState -> LedgerState -> DateRange -> Axis -> AccountId -> DimensionView
dimensionViewForAccount state ledger range axis account =
    buildView state ledger range axis (Just account)


buildView
    :: ManagementState
    -> LedgerState
    -> DateRange
    -> Axis
    -> Maybe AccountId
    -> DimensionView
buildView state ledger range axis account =
    DimensionView {
        dvAxis = axis
        , dvRows = rows
        , dvTotal = total
        , dvLedgerTotal = ledgerTotal
        , dvReconciles = total == ledgerTotal
        , dvHistory = tagHistory state
        }
    where
        lines' =
            [ (axisKeyOf axis (effectiveTags state e l), signedAmount l, LineId (entryId e) (lineNo l))
            | e <- findPostedEntries ledger
            , containsDay range (accountingDate e)
            , l <- journalLines e
            , maybe True (== lineAccount l) account
            ]
        total = sum [n | (_, n, _) <- rows]
        ledgerTotal = ledgerMovement ledger range (\l -> maybe True (== lineAccount l) account)
        grouped :: Map AxisKey (Integer, [LineId])
        grouped =
            Map.fromListWith
                (\(n, ids) (m, ids') -> (n + m, ids' <> ids))
                [(key, (n, [i])) | (key, n, i) <- lines']
        rows =
            sortOn
                (\(key, _, _) -> key)
                [(key, n, ids) | (key, (n, ids)) <- Map.toList grouped]


-- | 期間の元帳の増減（借方を正）。割当を見ずに求め、軸ごとの集計の漏れや重複を見つける（MG1・MG8）。
ledgerMovement :: LedgerState -> DateRange -> (JournalLine -> Bool) -> Integer
ledgerMovement ledger range wanted =
    sum
        [ signedAmount l
        | e <- findPostedEntries ledger
        , containsDay range (accountingDate e)
        , l <- journalLines e
        , wanted l
        ]


-- | 明細の割当の、ある軸の値。
axisKeyOf :: Axis -> LineTags -> AxisKey
axisKeyOf axis tags = case axis of
    OfficeAxis -> maybe UnassignedKey OfficeKey (tagOffice tags)
    DepartmentAxis -> maybe UnassignedKey DepartmentKey (tagDepartment tags)
    CustomAxis dimension ->
        maybe UnassignedKey (CustomKey dimension) (Map.lookup dimension (tagCustom tags))


-- 部門のロールアップ ----------------------------------------------------------

-- | 階層の選び方。組み替えは使った版を根拠に付ける（6.24.2）。
data HierarchyChoice
    = -- | 明細の会計日に有効だった版で寄せる
      HierarchyAsOfDate
    | -- | 指定した適用開始日の版で過去を組み替える
      HierarchyRestated Day
    deriving stock (Eq, Show)


data DepartmentView = DepartmentView {
    deptLeafRows :: [(Maybe DepartmentId, Integer)]
    , deptRollupRows :: [(Maybe DepartmentId, Integer)]
    , deptTotal :: Integer
    , deptLedgerTotal :: Integer
    , deptReconciles :: Bool
    , deptRestated :: Maybe Day
    }
    deriving stock (Eq, Show)


{- | 部門集計（MG8）。末端の行と、上位部門へ寄せた行の両方を返す。
未割当は 'Nothing' の行として明示する。
-}
departmentRollupView
    :: ManagementState
    -> LedgerState
    -> DateRange
    -> HierarchyChoice
    -> AccountId
    -> DepartmentView
departmentRollupView state ledger range choice account =
    DepartmentView {
        deptLeafRows = Map.toList leafTotals
        , deptRollupRows = Map.toList rollupTotals
        , deptTotal = total
        , deptLedgerTotal = ledgerTotal
        , deptReconciles = total == ledgerTotal
        , deptRestated = case choice of
            HierarchyRestated day -> Just day
            HierarchyAsOfDate -> Nothing
        }
    where
        entries =
            [ e
            | e <- findPostedEntries ledger
            , containsDay range (accountingDate e)
            ]
        tagged =
            [ ( accountingDate e
              , tagDepartment (effectiveTags state e l)
              , signedAmount l
              )
            | e <- entries
            , l <- journalLines e
            , lineAccount l == account
            ]
        total = sum leafTotals
        ledgerTotal = ledgerMovement ledger range ((== account) . lineAccount)
        leafTotals =
            Map.fromListWith (+) [(dept, n) | (_, dept, n) <- tagged]
        rollupTotals =
            Map.fromListWith
                (+)
                ( [(Just (departmentId d), 0) | d <- findAllDepartments state]
                    <> [(dept, n) | (_, dept, n) <- tagged]
                    <> [ (Just ancestor, n)
                       | (date, Just dept, n) <- tagged
                       , ancestor <- ancestorsFor date dept
                       ]
                )
        ancestorsFor date dept = case choice of
            HierarchyAsOfDate ->
                maybe [] (`departmentAncestors` dept) (hierarchyAt date state)
            HierarchyRestated day ->
                maybe [] (`departmentAncestors` dept) (hierarchyAt day state)


data OfficeDepartmentView = OfficeDepartmentView {
    odRows :: [((Maybe OfficeId, Maybe DepartmentId), Integer)]
    , odTotal :: Integer
    , odReconciles :: Bool
    }
    deriving stock (Eq, Show)


-- | 拠点×部門の組合せ集計（FR-MGT-002）。未割当は 'Nothing' で明示する。
officeDepartmentView
    :: ManagementState
    -> LedgerState
    -> DateRange
    -> AccountId
    -> OfficeDepartmentView
officeDepartmentView state ledger range account =
    OfficeDepartmentView {
        odRows = Map.toList totals
        , odTotal = total
        , odReconciles = total == ledgerMovement ledger range ((== account) . lineAccount)
        }
    where
        total = sum totals
        totals =
            Map.fromListWith
                (+)
                [ ( (tagOffice tags, tagDepartment tags)
                  , signedAmount l
                  )
                | e <- findPostedEntries ledger
                , containsDay range (accountingDate e)
                , l <- journalLines e
                , lineAccount l == account
                , let
                    tags = effectiveTags state e l
                ]
