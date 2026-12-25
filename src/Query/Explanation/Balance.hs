-- | 残高の構成要素と、その由来（FR-TRC-021・022）
module Query.Explanation.Balance
    ( Contribution (..)
    , BalanceGroupKey (..)
    , BalanceGroup (..)
    , BalanceExplanation (..)
    , explainBalance
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (bookChart, bookDecisions, bookEvidence, bookLedger)
import Domain.Reporting (ReportRange (..), rangeIncludes)
import Domain.Shared.Id (LineId (..), PolicyRef)
import Domain.Shared.Money (Money (..), functionalMoney, minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal


-- 残高 -----------------------------------------------------------------------

-- | 残高への寄与明細一件と、その由来。
data Contribution = Contribution {
    contributionLine :: LineId
    , contributionEntry :: Journal.EntryId
    , contributionDate :: Day
    , contributionSide :: Account.Side
    , contributionAmount :: Money
    -- ^ 残高の通常側を正とした寄与額
    , contributionOrigin :: Journal.Origin
    , contributionDecisions :: [Decision.DecisionId]
    , contributionFacts :: [Fact.FactId]
    , contributionEvidence :: [Evidence.EvidenceId]
    , contributionPolicies :: [PolicyRef]
    , contributionTx :: Maybe TxRef
    , contributionGaps :: [Gap]
    }
    deriving stock (Eq, Show)


data BalanceGroupKey
    = ByDecisions [Decision.DecisionId]
    | ByManual Reason
    | ByReversal Journal.EntryId Reason
    | ByCorrection Journal.EntryId
    | ByOpening Reason
    | ByRecurrence Journal.EntryId
    | ByScheduledReversal Journal.EntryId
    | ByAllocation Journal.EntryId
    | -- | 返済の予定の回・利息の見越し（設計書 6.34.3）
      BySchedule Journal.EntryId
    deriving stock (Eq, Ord, Show)


data BalanceGroup = BalanceGroup {
    groupKey :: BalanceGroupKey
    , groupAmount :: Money
    , groupContributions :: [Contribution]
    }
    deriving stock (Eq, Show)


data BalanceExplanation = BalanceExplanation {
    balanceAccount :: Account.AccountId
    , balanceAccountCode :: Text
    , balanceAccountName :: Text
    , balanceRange :: Maybe ReportRange
    -- ^ 数えた範囲。'Nothing' はすべての記録
    , balanceAmount :: Money
    -- ^ 通常側を正とした残高（借方合計と貸方合計の差から導出）
    , balanceDebitTotal :: Money
    , balanceCreditTotal :: Money
    , balanceGroups :: [BalanceGroup]
    , balanceContributions :: [Contribution]
    , balancePolicies :: [PolicyRef]
    , balanceGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | なぜこの残高か（FR-TRC-021・022、要件定義 17.5）。
確定済み仕訳だけを集計し、取消仕訳と反対仕訳は両方を示して差し引く
（消えたように見せない）。下書きは含めない。
-}
explainBalance
    :: TraceProjection -> Account.AccountId -> Maybe ReportRange -> Either TraceError BalanceExplanation
explainBalance projection accountId range =
    case Account.findAccount accountId (bookChart state) of
        Nothing -> Left (UnknownNode (EntityNode (RefAccount accountId)))
        Just account ->
            let
                normal = Account.deriveNormalSide account
                -- 集計科目の残高は、下の科目の明細から成る
                accounts = Account.deriveSubtree accountId (bookChart state)
                counted =
                    [ (entry, line)
                    | entry <- Journal.findPostedEntries (bookLedger state)
                    , maybe True (`rangeIncludes` Journal.accountingDate entry) range
                    , line <- Journal.journalLines entry
                    , Set.member (Journal.lineAccount line) accounts
                    ]
                contributions =
                    sortOn
                        (\c -> (contributionDate c, contributionLine c))
                        [contributionOf normal entry line | (entry, line) <- counted]
                totalOn side =
                    sum
                        [minor (toMoney (Journal.lineAmount line)) | (_, line) <- counted, Journal.lineSide line == side]
                debitTotal = totalOn Account.Debit
                creditTotal = totalOn Account.Credit
                amount = Account.deriveNormalBalance account debitTotal creditTotal
                groups =
                    [ BalanceGroup
                        key
                        (functionalMoney (sum [minor (contributionAmount c) | c <- members]))
                        members
                    | (key, members) <-
                        Map.toList
                            (Map.fromListWith (flip (<>)) [(groupKeyOf c, [c]) | c <- contributions])
                    ]
            in
                Right
                    BalanceExplanation {
                        balanceAccount = accountId
                        , balanceAccountCode = Account.code account
                        , balanceAccountName = Account.name account
                        , balanceRange = range
                        , balanceAmount = functionalMoney amount
                        , balanceDebitTotal = functionalMoney debitTotal
                        , balanceCreditTotal = functionalMoney creditTotal
                        , balanceGroups = groups
                        , balanceContributions = contributions
                        , balancePolicies =
                            Set.toList $
                                Set.fromList (concatMap contributionPolicies contributions)
                        , balanceGaps =
                            nubOrd (concatMap contributionGaps contributions)
                        }
    where
        state = projectionState projection
        contributionOf normal entry line =
            let
                decisions = Journal.originDecisions (Journal.origin entry)
                facts = concatMap decisionFacts decisions
                evidence =
                    nubOrd $
                        concatMap (evidenceOf . RefFact) facts
                            <> concatMap (evidenceOf . RefDecision) decisions
                            <> evidenceOf (RefJournal (Journal.entryId entry))
                policies =
                    mapMaybe
                        (\d -> Decision.decisionPolicy =<< Decision.findDecision d (bookDecisions state))
                        decisions
            in
                Contribution {
                    contributionLine =
                        LineId (Journal.entryId entry) (Journal.lineNo line)
                    , contributionEntry = Journal.entryId entry
                    , contributionDate = Journal.accountingDate entry
                    , contributionSide = Journal.lineSide line
                    , contributionAmount = functionalMoney (Journal.amountOn normal line)
                    , contributionOrigin = Journal.origin entry
                    , contributionDecisions = decisions
                    , contributionFacts = facts
                    , contributionEvidence = evidence
                    , contributionPolicies = policies
                    , contributionTx =
                        summaryRecordedIn
                            =<< nodeSummary
                                projection
                                (EntityNode (RefJournal (Journal.entryId entry)))
                    , contributionGaps =
                        originGaps (Journal.origin entry)
                            <> [EvidenceMissing | null evidence]
                            <> [ TxUnknown
                               | not
                                    ( isJust
                                        (summaryRecordedIn =<< nodeSummary projection (EntityNode (RefJournal (Journal.entryId entry))))
                                    )
                               ]
                    }
        groupKeyOf contribution = case contributionOrigin contribution of
            Journal.FromDecisions decisions -> ByDecisions (toList decisions)
            Journal.Manual reason -> ByManual reason
            Journal.ReversalOf original reason -> ByReversal original reason
            Journal.CorrectionOf original _ _ -> ByCorrection original
            Journal.AdjustmentOf original _ -> ByCorrection original
            Journal.OpeningBalance reason -> ByOpening reason
            Journal.FromRecurrence _ -> ByRecurrence (contributionEntry contribution)
            Journal.ScheduledReversalOf original -> ByScheduledReversal original
            Journal.FromAllocation _ _ -> ByAllocation (contributionEntry contribution)
            Journal.FromSchedule _ _ -> BySchedule (contributionEntry contribution)
        decisionFacts decision =
            maybe [] (Map.keys . Decision.decisionBasedOn) $
                Decision.findDecision decision (bookDecisions state)
        evidenceOf subject =
            [ Evidence.linkedEvidence link
            | link <- Evidence.findLinksOf subject (bookEvidence state)
            , Evidence.linkStatus link == Evidence.Linked
            ]
