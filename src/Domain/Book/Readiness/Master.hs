-- | 取引先・拠点・部門・契約の点検。
module Domain.Book.Readiness.Master
    ( closedAssignmentCheck
    , lookAlikeCheck
    , lookAlikeContractCheck
    )
where

import Domain.Book.Readiness.Input
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref

import Domain.Contract qualified as Contract
import Domain.Ledger.Journal qualified as Journal
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty


-- | 会計日に開いていない拠点・部門に割り当てた、確定済みの明細（CHK-MST-05、MG3・MG7）。
closedAssignmentCheck :: DateRange -> ReadinessState -> CheckResult
closedAssignmentCheck range state
    | null entries = notApplicable "CHK-MST-05"
    | otherwise =
        mkCheckResult
            "CHK-MST-05"
            Warning
            [ Finding
                (RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)) : foldMap (pure . RefOffice) office)
            | entry <- entries
            , (line, office) <-
                Management.findClosedAssignments (readinessManagement state) (readinessOffices state) entry
            ]
    where
        entries = inScopeEntries range Journal.findActiveEntries state


-- | 同じ相手の二重の登録かもしれない取引先（CHK-MST-06）。別の相手なら残ってよいので、参考として示す。
lookAlikeCheck :: ReadinessState -> CheckResult
lookAlikeCheck state
    | null (Counterparty.findAllCounterparties parties) = notApplicable "CHK-MST-06"
    | otherwise =
        mkCheckResult
            "CHK-MST-06"
            Info
            (map (Finding . map RefCounterparty) (Counterparty.findLookAlikeCounterparties parties))
    where
        parties = readinessCounterparties state


-- | 同じ契約の二重の登録かもしれない契約（CHK-CTR-01）。二重だと、支払いの予定を二度数える。別の契約なら残ってよい。
lookAlikeContractCheck :: ReadinessState -> CheckResult
lookAlikeContractCheck state
    | null (Contract.findAllContracts contracts) = notApplicable "CHK-CTR-01"
    | otherwise =
        mkCheckResult
            "CHK-CTR-01"
            Info
            (map (Finding . map RefContract) (Contract.findLookAlikeContracts contracts))
    where
        contracts = readinessContracts state
