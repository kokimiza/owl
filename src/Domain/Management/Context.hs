-- | 管理会計の判断に必要な、ほかの集約の読み取り専用の情報。
module Domain.Management.Context
    ( ManagementContext (..)
    )
where

import Data.Time.Calendar (Day)

import Domain.Ledger.JournalEntry (LedgerState)
import Domain.Master.JournalTemplate (JournalTemplateState)
import Domain.Master.Office (OfficeState)
import Domain.Period.FiscalYear (PeriodLookupResult)


data ManagementContext = ManagementContext {
    managementOffices :: OfficeState
    , managementLedger :: LedgerState
    , managementTemplates :: JournalTemplateState
    , managementPeriodOf :: Day -> PeriodLookupResult
    }
