-- | 管理会計の判断に必要な、ほかの集約の読み取り専用の情報。
module Domain.Management.Context
    ( ManagementContext (..)
    )
where

import Data.Time.Calendar (Day)

import Domain.Ledger.JournalEntry (LedgerState)
import Domain.Master.JournalTemplate (JournalTemplateId, JournalTemplateState)
import Domain.Master.Office (OfficeState)
import Domain.Period.FiscalYear (PeriodLookupResult)
import Domain.Shared.Occasion (Occasion)


data ManagementContext = ManagementContext {
    managementOffices :: OfficeState
    , managementLedger :: LedgerState
    , managementTemplates :: JournalTemplateState
    , managementPeriodOf :: Day -> PeriodLookupResult
    , managementOccasion :: Occasion
    , hasSeenTemplate :: JournalTemplateId -> Bool
    -- ^ 書いた人が、今の仕訳辞書の内容を知っていたか。知らなければ、辞書の明細と突き合わせられない
    }
