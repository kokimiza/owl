-- | 明細の割当の検証と、転記後の再分類（設計書 6.24.1、MG3・MG4・MG7）。
module Domain.Management.LineTagService
    ( validateLineTags
    , validateLineTagsOn
    , reassignLineTags
    , findClosedAssignments
    )
where

import Control.Monad (mfilter)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry
import Domain.Management.Context
import Domain.Management.Department (isOpenOn)
import Domain.Management.Dimension (dimensionValues, isValueUsableOn)
import Domain.Management.Error
import Domain.Management.Event
import Domain.Management.State
import Domain.Management.Tags
import Domain.Master.Office (OfficeId, OfficeState, findOffice, isOfficeOpenOn)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


{- | 明細の割当が会計日に使えるか（MG3・MG7）。

拠点は開設日から閉鎖日まで、部門は開設中でその日の階層の末端、
分析軸の値は有効期間内で軸が使用停止していないこと。消費税の記録は、それ自身と矛盾しないこと。
過去の割当の解決（集計）には使わない。停止後も集計では解決できる。
-}
validateLineTags :: ManagementState -> OfficeState -> Day -> LineTags -> [TagProblem]
validateLineTags state offices day tags =
    [ OfficeProblem i | Just i <- [tagOffice tags], not (any (isOfficeOpenOn day) (findOffice i offices))
    ]
        <> [ DepartmentProblem i
           | Just i <- [tagDepartment tags]
           , not (any (isOpenOn day) (findDepartment i state) && isLeafDepartment day i state)
           ]
        <> [ DimensionValueProblem dimension value
           | (dimension, value) <- Map.toList (tagCustom tags)
           , not (any (isValueUsableOn day value) (findDimension dimension state))
           ]
        <> [TaxProblem | Just tax <- [tagTax tags], not (isConsistentTax tax)]


{- | 'validateLineTags' を場面に合わせる。拠点・部門の閉鎖、階層の変更、軸の値の停止は後からいつでもできるので、
受け取った記録では、登録のない値への割当と、矛盾した消費税の記録だけを断る。
-}
validateLineTagsOn
    :: Occasion -> ManagementState -> OfficeState -> Day -> LineTags -> [TagProblem]
validateLineTagsOn = \case
    Recording -> validateLineTags
    Receiving -> \state offices day -> filter (not . isRegistered state offices) . validateLineTags state offices day
    where
        isRegistered state offices = \case
            OfficeProblem i -> isJust (findOffice i offices)
            DepartmentProblem i -> isJust (findDepartment i state)
            DimensionValueProblem dimension value ->
                any (Map.member value . dimensionValues) (findDimension dimension state)
            TaxProblem -> False


{- | 会計日に開いていない拠点・部門に割り当てた明細（拠点なら、その拠点とともに。CHK-MST-05）。

記帳した後に閉じても、並行して閉じても、金額は変わらないので断らない。割り当てを直すかどうかは人が決める。
ほかの仕訳を写した仕訳は、写した元の方で示す。
-}
findClosedAssignments
    :: ManagementState -> OfficeState -> JournalEntry -> [(JournalLine, Maybe OfficeId)]
findClosedAssignments state offices entry
    | reproducesOriginal entry = []
    | otherwise =
        [ (line, closedOffice)
        | line <- journalLines entry
        , let
            tags = effectiveTags state entry line
        , let
            closedOffice = mfilter isOfficeClosed (tagOffice tags)
        , isJust closedOffice || any isDepartmentClosed (tagDepartment tags)
        ]
    where
        day = accountingDate entry
        isOfficeClosed = any (not . isOfficeOpenOn day) . (`findOffice` offices)
        isDepartmentClosed = any (not . isOpenOn day) . (`findDepartment` state)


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
        problems =
            validateLineTagsOn
                (managementOccasion ctx)
                state
                (managementOffices ctx)
                (accountingDate entry)
                tags
    toEither $
        TagReassignment i number current tags reason
            <$ ( check (current /= tags) (ReassignTagsUnchanged i number)
                    *> check (null problems) (InvalidLineTags problems)
               )
    where
        orElse err = maybe (Left [err]) Right
