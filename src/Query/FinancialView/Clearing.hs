-- | 発生側の未消込明細の一覧
module Query.FinancialView.Clearing
    ( ClearingRow (..)
    , clearingEntry
    , clearingLabel
    , clearingRows
    , openItemRows
    )
where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book (BookState, bookChart, bookClearing, bookLedger)
import Domain.Book.Account (AccountId, AccountType (..), accountId, accountType, code, name)
import Domain.Clearing
    ( OpenItemKind (..)
    , Outstanding (..)
    , isSettled
    , outstandingLine
    , outstandingOn
    , outstandingRemaining
    )
import Domain.Ledger.Journal
    ( EntryId
    , accountingDate
    , description
    , lineAmount
    , lineCounterparty
    , lineDueDate
    )
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor, toMoney)
import Query.FinancialView.Common


data ClearingRow = ClearingRow {
    clearingDate :: Day
    , clearingLine :: LineId
    , clearingAccountId :: AccountId
    , clearingAccountCode :: Text
    , clearingAccountName :: Text
    , clearingAccountType :: AccountType
    , clearingCounterpartyId :: Maybe CounterpartyId
    , clearingCounterparty :: Maybe Text
    , clearingDescription :: Text
    , clearingOriginal :: Integer
    , clearingRemaining :: Integer
    , clearingDueDate :: Maybe Day
    , clearingOverdue :: Bool
    -- ^ 残高があり、支払期日が @asOf@ より前
    }
    deriving stock (Eq, Show)


clearingEntry :: ClearingRow -> EntryId
clearingEntry r = let LineId entry _ = clearingLine r in entry


-- | 相手の名前。取引先のない明細は摘要で示す。
clearingLabel :: ClearingRow -> Text
clearingLabel r = fromMaybe (clearingDescription r) (clearingCounterparty r)


-- | @asOf@ の時点で残高のある、発生側の未消込明細（期日・会計日の順）。
clearingRows :: Day -> BookState -> [ClearingRow]
clearingRows asOf = filter ((> 0) . clearingRemaining) . openItemRows asOf


-- | @asOf@ の時点の、発生側の未消込明細（決済し終えたものを含む）。時点の規則は 'outstandingOn' が持つ。
openItemRows :: Day -> BookState -> [ClearingRow]
openItemRows asOf state =
    sortOn
        (\r -> (clearingDueDate r, clearingDate r, clearingLine r))
        [ ClearingRow
            (accountingDate entry)
            (outstandingLine item)
            (accountId account)
            (code account)
            (name account)
            (accountType account)
            (lineCounterparty line)
            (counterpartyNameOf state line)
            (description entry)
            (minor (toMoney (lineAmount line)))
            (outstandingRemaining item)
            (lineDueDate line)
            (not (isSettled item) && maybe False (< asOf) (lineDueDate line))
        | item <- outstandingOn (bookChart state) (bookLedger state) (bookClearing state) asOf
        , outstandingKind item == Origination
        , let
            entry = outstandingEntry item
            line = outstandingJournalLine item
            account = outstandingAccount item
        ]
