-- | 記録のノード：消込・照合・報告・締め・マスタ・資産・評価
module Query.Traceability.ReportNodes
    ( clearingNode
    , reconciliationNode
    , reportNodes
    , closeNode
    , accountNodes
    , resourceNode
    , officeNode
    , counterpartyNode
    , templateNode
    , assessmentNode
    )
where

import Data.Maybe (fromMaybe)

import Data.Map.Strict qualified as Map

import Domain.Shared.Money (Currency (JPY), Money (..), minor, toMoney)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability.Node
import Query.Traceability.RecordNodes
import Query.Traceability.Summary

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report


clearingNode :: Clearing.Clearing -> NodeSummary
clearingNode c =
    summarize
        (entity (RefClearing (Clearing.clearingId c)))
        (fromMaybe (nodeLabel (entity (RefClearing (Clearing.clearingId c)))) (Clearing.memo c))
        ( Just
            ( Money
                JPY
                (sum [minor (toMoney (Clearing.allocatedAmount a)) | a <- Clearing.allocationList c])
            )
        )
        (Just (Clearing.appliedOn c))
        ( case Clearing.clearingStatus c of
            Clearing.Active -> NodeActive
            Clearing.Cancelled reason -> NodeCancelled reason
        )
        []


reconciliationNode :: Reconciliation.Reconciliation -> NodeSummary
reconciliationNode r =
    summarize
        (entity (RefReconciliation (Reconciliation.reconciliationId r)))
        (nodeLabel (entity (RefReconciliation (Reconciliation.reconciliationId r))))
        Nothing
        Nothing
        ( case Reconciliation.reconciliationStatus r of
            Reconciliation.ReconciliationDraft -> NodeDraft
            Reconciliation.ReconciliationConfirmedStatus _ _ -> NodeActive
            Reconciliation.ReconciliationSupersededStatus successor _ _ ->
                NodeSuperseded (entity (RefReconciliation successor)) Nothing
        )
        []


reportNodes :: Report.FinalizedReport -> [NodeSummary]
reportNodes r =
    summarize
        (entity (RefReport (Report.finalizedId r)))
        (Report.reportTitle (Report.finalizedEdition r))
        Nothing
        (Report.approvedOn r)
        NodeActive
        []
        : [ summarize
                (FigureNode (FigureRef (Report.finalizedId r) (Report.figureKey f)))
                (Report.figureLabel f)
                (Just (Report.figureAmount f))
                Nothing
                NodeActive
                []
          | f <- flattenFigures (Report.statementFigures (Report.finalizedStatement r))
          ]


closeNode :: Closing.PeriodClose -> NodeSummary
closeNode c =
    summarize
        (entity (RefClose (Closing.closeId c)))
        (nodeLabel (entity (RefClose (Closing.closeId c))))
        Nothing
        Nothing
        ( case Closing.closeStatus c of
            Closing.Active -> NodeActive
            Closing.Reopened reason -> NodeReopened reason
        )
        []


accountNodes :: Account.Account -> [NodeSummary]
accountNodes a =
    summarize
        (entity (RefAccount (Account.accountId a)))
        (Account.code a <> " " <> Account.name a)
        Nothing
        Nothing
        ( case Account.status a of
            Account.Active -> NodeActive
            Account.Inactive reason -> NodeInactive reason
        )
        []
        : [ summarize
                (entity (RefSubaccount (Account.subaccountId sub)))
                (Account.subaccountName sub)
                Nothing
                Nothing
                ( case Account.subaccountStatus sub of
                    Account.Active -> NodeActive
                    Account.Inactive reason -> NodeInactive reason
                )
                []
          | sub <- Map.elems (Account.subaccountsOf a)
          ]


resourceNode :: Asset.EconomicResource -> NodeSummary
resourceNode r =
    summarize
        (entity (RefResource (Asset.resourceId r)))
        (Asset.resourceName (Asset.resourceInput r))
        Nothing
        (Just (Asset.acquiredOn (Asset.resourceInput r)))
        NodeActive
        []


officeNode :: Office.Office -> NodeSummary
officeNode o =
    summarize
        (entity (RefOffice (Office.officeId o)))
        (Office.officeName (Office.officeContent o))
        Nothing
        Nothing
        NodeActive
        []


counterpartyNode :: Counterparty.Counterparty -> NodeSummary
counterpartyNode c =
    summarize
        (entity (RefCounterparty (Counterparty.counterpartyId c)))
        (Counterparty.counterpartyName (Counterparty.counterpartyContent c))
        Nothing
        Nothing
        ( case Counterparty.counterpartyStatus c of
            Counterparty.Active -> NodeActive
            Counterparty.Inactive reason -> NodeInactive reason
        )
        []


templateNode :: JournalTemplate.JournalTemplate -> NodeSummary
templateNode t =
    summarize
        (TemplateNodeRef (JournalTemplate.journalTemplateId t))
        (JournalTemplate.jtName (JournalTemplate.journalTemplateContent t))
        Nothing
        Nothing
        ( case JournalTemplate.journalTemplateStatus t of
            JournalTemplate.Active -> NodeActive
            JournalTemplate.Inactive reason -> NodeInactive reason
        )
        []


assessmentNode :: Assessment.Assessment -> NodeSummary
assessmentNode a =
    summarize
        (entity (RefAssessment (Assessment.assessmentId a)))
        (nodeLabel (entity (RefAssessment (Assessment.assessmentId a))))
        Nothing
        (Just (Assessment.assessmentDay a))
        ( case Assessment.assessmentStatus a of
            Assessment.Proposed -> NodeDraft
            Assessment.Confirmed -> NodeActive
            Assessment.Withdrawn reason -> NodeWithdrawn reason
            Assessment.Superseded successor reason ->
                NodeSuperseded (entity (RefAssessment successor)) (Just reason)
        )
        []
