-- | 会計期間の判定と、期間の方針・科目の利用状況（設計書 6.1・6.2）。
module Domain.Book.Context.Period
    ( findBookPeriod
    , bookPoliciesDuring
    , accountUsage
    )
where

import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book.State
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Money (minor, toMoney)

import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy


findBookPeriod :: BookState -> Day -> Period.PeriodLookupResult
findBookPeriod state date = Period.findPeriod (Closing.closedPeriods (bookClosings state)) date (bookYears state)


bookPoliciesDuring :: DateRange -> BookState -> [PolicyRef]
bookPoliciesDuring range = map Policy.versionRef . Policy.policyVersionsDuring range . bookPolicies


accountUsage :: BookState -> Account.AccountId -> Account.AccountUsage
accountUsage state account = Account.AccountUsage balanceIsZero (any hasRemaining lines')
    where
        ledger = bookLedger state
        balanceIsZero = Map.findWithDefault 0 account (Journal.deriveNetByAccount ledger) == 0
        lines' = concatMap Journal.lineIds (Journal.findActiveEntries ledger)
        hasRemaining line = case Clearing.findOpenItem (bookChart state) ledger line of
            Just item
                | Clearing.itemAccount item == account ->
                    let
                        allocated =
                            sum
                                (map (Clearing.calculateAllocatedOn line) (Clearing.findActiveClearingsOn line (bookClearing state)))
                    in
                        allocated < minor (toMoney (Clearing.originalAmount item))
            _ -> False
