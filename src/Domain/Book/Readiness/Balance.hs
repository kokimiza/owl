-- | 資産・未決済・事業所の点検。
module Domain.Book.Readiness.Balance
    ( assetChecks
    , openItemChecks
    , officeCheck
    , masterReferenceCheck
    , subaccountCodeCheck
    , missingAssignmentCheck
    , accruedInterestCheck
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)

import Data.Map.Strict qualified as Map

import Domain.Book.Readiness.Input
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref

import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Contract.InterestReview qualified as Contract
import Domain.Contract.Schedule qualified as Contract
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office


assetChecks :: DateRange -> ReadinessState -> [CheckResult]
assetChecks range state =
    [ checkRefs
        "CHK-AST-01"
        Warning
        (not (null (Asset.assetValuations assets)))
        ( map
            RefResource
            ( Asset.missingDepreciation
                (readinessPeriodOf state)
                range
                (readinessPolicies state)
                (readinessLedger state)
                assets
            )
        )
    ]
    where
        assets = readinessAssets state


openItemChecks :: DateRange -> ReadinessState -> [CheckResult]
openItemChecks range state =
    [ checkRefs
        "CHK-INT-06"
        Error
        (not (null items))
        [RefLine line | (line, remaining) <- items, remaining < 0]
    , checkRefs
        "CHK-OPN-01"
        Info
        (not (null items))
        [RefLine line | (line, remaining) <- items, remaining > 0]
    ]
    where
        items =
            [ (Clearing.outstandingLine item, Clearing.outstandingRemaining item)
            | item <-
                Clearing.outstandingOn
                    (readinessChart state)
                    (readinessLedger state)
                    (readinessClearing state)
                    (rangeEnd range)
            ]


-- | 拠点の整合（CHK-MST-01、MS1・MS2）。帳簿全体の状態を対象にし、受信・復元したデータの不整合も検出する。
officeCheck :: ReadinessState -> CheckResult
officeCheck state =
    mkCheckResult
        "CHK-MST-01"
        Error
        (map (Finding . refs) (Office.validateOffices (readinessOffices state)))
    where
        refs = \case
            Office.NoPrimaryOffice -> []
            Office.ManyPrimaryOffices offices -> map RefOffice offices
            Office.ClosedPrimaryOffice office -> [RefOffice office]
            Office.OfficeDatesInverted office -> [RefOffice office]


{- | 記録からマスタへの参照の整合（CHK-MST-02、MS4・MS5・J13）。確定仕訳の明細・事実・証憑が
解決できない取引先を参照していないか、確定仕訳の明細の補助科目がその明細の勘定科目にあるかを見る。
正しい 'decide' の結果だけからは生じないが、受信・復元したデータを検査する。下書きは記録ではないので対象にしない。
-}
masterReferenceCheck :: ReadinessState -> CheckResult
masterReferenceCheck state =
    mkCheckResult "CHK-MST-02" Error (map Finding (lineFindings <> factFindings <> evidenceFindings))
    where
        parties = readinessCounterparties state
        chart = readinessChart state
        unknown c = null (Counterparty.findCounterparty c parties)
        lineFindings =
            [ finding
            | e <- Journal.findPostedEntries (readinessLedger state)
            , l <- Journal.journalLines e
            , let
                at = RefLine (LineId (Journal.entryId e) (Journal.lineNo l))
            , finding <-
                [[at, RefCounterparty c] | Just c <- [Journal.lineCounterparty l], unknown c]
                    <> [ [at, RefSubaccount s]
                       | Just s <- [Journal.lineSubaccount l]
                       , null (Account.findSubaccount (Journal.lineAccount l) s chart)
                       ]
            ]
        factFindings =
            [ [RefFact (Fact.factId f), RefCounterparty c]
            | f <- Fact.allFacts (readinessFacts state)
            , c <-
                nubOrd
                    [c | r <- toList (Fact.factRevisions f), Just c <- [Fact.counterparty (Fact.revisionContent r)]]
            , unknown c
            ]
        evidenceFindings =
            [ [RefEvidence (Evidence.evidenceId e), RefCounterparty c]
            | e <- Evidence.findAllEvidence (readinessEvidence state)
            , Just c <- [Evidence.evidenceCounterparty e]
            , unknown c
            ]


-- | 同じ勘定科目の中の補助科目コードの重複（CHK-MST-03、A8）。無効化した補助科目も含める。
subaccountCodeCheck :: ReadinessState -> CheckResult
subaccountCodeCheck state =
    mkCheckResult
        "CHK-MST-03"
        Error
        [ Finding (map RefSubaccount ids)
        | account <- Account.findAllAccounts (readinessChart state)
        , ids <-
            Map.elems
                ( Map.fromListWith
                    (flip (<>))
                    [ (Account.subaccountCode s, [Account.subaccountId s])
                    | s <- Map.elems (Account.subaccountsOf account)
                    ]
                )
        , length ids > 1
        ]


{- | 補助科目・分析軸を必須にした科目に残る、指定のない明細（CHK-MST-04、J13・MG2）。必須化は過去の転記に
さかのぼらず、並行した転記とも統合するので誤りではない。後から訂正できるよう、参考として示す。
-}
missingAssignmentCheck :: DateRange -> ReadinessState -> CheckResult
missingAssignmentCheck range state
    | any Account.requiresAssignment (Account.findAllAccounts chart) =
        mkCheckResult
            "CHK-MST-04"
            Info
            [ Finding
                [ RefLine (LineId (Journal.entryId entry) (Journal.lineNo line))
                , RefAccount (Journal.lineAccount line)
                ]
            | entry <- inScopeEntries range Journal.findActiveEntries state
            , line <- Journal.findUnassignedLines chart entry
            ]
    | otherwise = notApplicable "CHK-MST-04"
    where
        chart = readinessChart state


-- | 条件の変更などで、今の条件による額と合わなくなった利息の見越し・繰延べ（6.34.4）。直すかどうかは人が決める。
accruedInterestCheck :: DateRange -> ReadinessState -> CheckResult
accruedInterestCheck range state =
    checkRefs
        "CHK-SCH-01"
        Warning
        (not (null accrued))
        ( map
            RefJournal
            ( Contract.outdatedInterest
                (readinessContractContext state)
                (readinessLedger state)
                (readinessContracts state)
                accrued
            )
        )
    where
        accrued =
            [ (Journal.entryId entry, contract, day)
            | entry <- inScopeEntries range Journal.findActiveEntries state
            , Journal.FromSchedule contract (Contract.InterestThrough day) <- [Journal.origin entry]
            ]
