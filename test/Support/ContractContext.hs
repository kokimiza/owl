-- | 契約の判断の試験で使う、ほかの集約の事実の見本。
module Support.ContractContext (openContext) where

import Domain.Contract (ContractContext (..))
import Domain.Shared.Occasion (Occasion (..))


-- | 取引先も証憑もすべてあり、仕訳と充当の規則はない、記録するときの文脈。
openContext :: ContractContext
openContext =
    ContractContext {
        counterpartyExists = const True
        , evidenceExists = const True
        , businessCalendar = const (Just True)
        , settlingJournal = const Nothing
        , statutoryOrder = const Nothing
        , contractOccasion = Recording
        , hasSeenContent = const True
        , hasSeenTerms = const True
        , hasSeenSettlement = \_ _ _ -> True
        }
