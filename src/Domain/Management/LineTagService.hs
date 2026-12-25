-- | 明細の割当の検証と、転記後の再分類（設計書 6.24.1、MG3・MG4・MG7）。
module Domain.Management.LineTagService
    ( validateLineTags
    , reassignLineTags
    )
where

import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry
import Domain.Management.Context
import Domain.Management.Department (isOpenOn)
import Domain.Management.Dimension (isValueUsableOn)
import Domain.Management.Error
import Domain.Management.Event
import Domain.Management.State
import Domain.Management.Tags
import Domain.Master.Office (OfficeState, closedOn, findOffice, officeContent, openedOn)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


{- | 明細の割当が会計日に使えるか（MG3・MG7）。

拠点は開設日から閉鎖日まで、部門は開設中でその日の階層の末端、
分析軸の値は有効期間内で軸が使用停止していないこと。
過去の割当の解決（集計）には使わない。停止後も集計では解決できる。
-}
validateLineTags :: ManagementState -> OfficeState -> Day -> LineTags -> [TagProblem]
validateLineTags state offices day tags =
    [OfficeProblem i | Just i <- [tagOffice tags], not (any isOfficeOpen (findOffice i offices))]
        <> [ DepartmentProblem i
           | Just i <- [tagDepartment tags]
           , not (any (isOpenOn day) (findDepartment i state) && isLeafDepartment day i state)
           ]
        <> [ DimensionValueProblem dimension value
           | (dimension, value) <- Map.toList (tagCustom tags)
           , not (any (isValueUsableOn day value) (findDimension dimension state))
           ]
    where
        isOfficeOpen office = openedOn (officeContent office) <= day && all (day <=) (closedOn office)


reassignLineTags
    :: ManagementContext
    -> EntryId
    -> Int
    -> LineTags
    -> Reason
    -> ManagementState
    -> Either [ManagementError] TagReassignment
reassignLineTags ctx i number tags reason state = do
    entry <- orElse (ReassignEntryNotFound i) (findEntry i (managementLedger ctx))
    toEither (check (entryStatus entry == Posted) (ReassignEntryNotPosted i))
    line <- orElse (ReassignLineNotFound i number) (findLine number entry)
    let
        current = effectiveTags state entry line
        problems = validateLineTags state (managementOffices ctx) (accountingDate entry) tags
    toEither $
        TagReassignment i number current tags reason
            <$ ( check (current /= tags) (ReassignTagsUnchanged i number)
                    *> check (null problems) (InvalidLineTags problems)
               )
    where
        orElse err = maybe (Left [err]) Right
