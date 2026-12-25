-- | 費用配賦：選んだ期間の、規則ごとの配賦
module Query.ManagementView.Allocation
    ( allocationReports
    )
where

import Data.Time.Calendar (Day)

import Domain.Book (BookState, bookChart, bookManagement)
import Domain.Book.Account (accountId, code, findAllAccounts)
import Domain.Management (findAllAllocations)
import Domain.Management.Tags (periodKeyOfDay)
import Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , allocationPreview
    )
import Query.ManagementView.Selection


-- 費用配賦 --------------------------------------------------------------------

{- | 選択期間（なければ当月）の配賦を規則ごとに組み立てる。
科目の選択は配賦元科目で、部門の選択は配賦先で絞る。
-}
allocationReports
    :: Day -> ManagementSelection -> BookState -> [AllocationReport]
allocationReports today selection state =
    [ filtered
    | rule <- findAllAllocations (bookManagement state)
    , let
        report = allocationPreview state period rule
    , maybe True (\account -> alrSourceAccountCode report == accountCodeOf account) (selAccount selection)
    , let
        filtered = case selDepartment selection of
            Nothing -> report
            Just department ->
                report {
                    alrRows =
                        [ row
                        | row <- alrRows report
                        , alrDepartmentId row == Just department
                        ]
                    }
    ]
    where
        period = maybe (periodKeyOfDay today) id (selPeriod selection)
        accountCodeOf account =
            case [code found | found <- findAllAccounts (bookChart state), accountId found == account] of
                found : _ -> found
                [] -> mempty
