-- | 各集約の判断に渡す、他の集約の事実（帳簿の状態から組み立てる）。
module Domain.Book.Context
    ( taxpayerContext
    , taxReturnContext
    , taxContext
    , KnownPremises (..)
    , taxContextsOf
    , preservationContext
    , contextsOfPeriod
    , storageContext
    , redactionContext
    , findUsableLocations
    , isOriginalRedacted
    , assessmentContext
    , Milestone (..)
    , affectedPeriods
    , correctionContext
    , decisionContext
    , assetContext
    , findBookPeriod
    , bookPoliciesDuring
    , reconciliationContext
    , reconciliationContextSeen
    , ingestionContext
    , accountUsage
    , ruleProposalFor
    , deadlineRuleSets
    , deadlineContext
    , receivedDeadlineContext
    , contractContext
    , isContractInBook
    , isRegisteredActor
    , managementContext
    )
where

import Domain.Book.Context.Agreement
import Domain.Book.Context.Assessment
import Domain.Book.Context.Evidence
import Domain.Book.Context.Ingestion
import Domain.Book.Context.Judgement
import Domain.Book.Context.Period
import Domain.Book.Context.Reconciliation
import Domain.Book.Context.Tax

