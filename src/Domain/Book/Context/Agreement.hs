-- | 契約・管理会計・利用者を参照する判断に渡す、その外の事実と、判断規則の提案（設計書 6.24・6.26・6.7.5）。
module Domain.Book.Context.Agreement
    ( ruleProposalFor
    , contractContext
    , isContractInBook
    , isRegisteredActor
    , managementContext
    )
where

import Data.Maybe (isJust)

import Domain.Book.Context.Period
import Domain.Book.State
import Domain.Shared.Occasion (Occasion)

import Domain.Actor.Registry qualified as ActorRegistry
import Domain.Book.Account qualified as Account
import Domain.Contract qualified as Contract
import Domain.Contract.SettlementService qualified as SettlementService
import Domain.Deadline qualified as Deadline
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.LegalRule qualified as LegalRule
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Policy qualified as Policy


{- | 事実に対する判断規則の提案（6.7.5）。事実の発生日に適用される方針の版で評価する。
提案は確定せず、複数一致では提案を作らない。
-}
ruleProposalFor :: BookState -> Fact.FactId -> Maybe Account.AccountId -> Policy.RuleApplication
ruleProposalFor state factId sourceAccount =
    case Fact.findFact factId (bookFacts state) of
        Nothing -> Policy.NoRuleMatched
        Just fact ->
            let
                content = Fact.revisionContent (Fact.currentRevision fact)
            in
                case Policy.applicablePolicy (Fact.occurredOn (Fact.dates content)) (bookPolicies state) of
                    Nothing -> Policy.NoRuleMatched
                    Just version -> Policy.applyRules version (Policy.RuleInput content sourceAccount)


isContractInBook :: BookState -> Contract.ContractId -> Bool
isContractInBook state i = isJust (Contract.findContract i (bookContracts state))


-- | 登録した利用者か。停止した利用者も含む。
isRegisteredActor :: BookState -> ActorRegistry.ActorId -> Bool
isRegisteredActor state i = isJust (ActorRegistry.findActor i =<< bookActors state)


-- | 契約の判断に必要な、契約の外の事実。
contractContext :: Occasion -> BookState -> Contract.ContractContext
contractContext occasion state =
    Contract.ContractContext {
        Contract.counterpartyExists = \cp -> isJust (Counterparty.findCounterparty cp (bookCounterparties state))
        , Contract.evidenceExists = \evidence -> isJust (Evidence.findEvidence evidence (bookEvidence state))
        , Contract.businessCalendar = Deadline.bankBusinessDay
        , Contract.settlingJournal = SettlementService.settlingJournalIn (bookLedger state)
        , Contract.statutoryOrder = \day -> do
            rule <- LegalRule.latestAdoptedRule allocationOrderRule day (bookLegalRules state)
            case LegalRule.value rule of
                LegalRule.AllocationOrder order -> Just (LegalRule.ruleRef rule, order)
                _ -> Nothing
        , Contract.contractOccasion = occasion
        , Contract.hasSeenContent = const True
        , Contract.hasSeenTerms = const True
        , Contract.hasSeenSettlement = \_ _ _ -> True
        }
    where
        allocationOrderRule = LegalRule.constantRuleId "civil-code.payment-allocation"


managementContext :: Occasion -> BookState -> Management.ManagementContext
managementContext occasion state =
    Management.ManagementContext {
        Management.managementOffices = bookOffices state
        , Management.managementLedger = bookLedger state
        , Management.managementTemplates = bookJournalTemplates state
        , Management.managementPeriodOf = findBookPeriod state
        , Management.managementOccasion = occasion
        , Management.hasSeenTemplate = const True
        }
