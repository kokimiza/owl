-- | 財務の一覧が共通に使う、帳簿からの読み取り
module Query.FinancialView.Common
    ( allEntries
    , postedEntries
    , accountOf
    , counterpartyNameOf
    , attachedTo
    )
where

import Data.List (sortOn)
import Data.Text (Text)

import Domain.Book (BookState, bookChart, bookCounterparties, bookLedger)
import Domain.Book.Account (Account, findAccount)
import Domain.Evidence (EvidenceId, SubjectEvidenceStatus (..))
import Domain.Ledger.Journal
    ( JournalEntry
    , JournalLine
    , accountingDate
    , entryId
    , findDraftEntries
    , findPostedEntries
    , lineAccount
    , lineCounterparty
    )
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)


allEntries :: BookState -> [JournalEntry]
allEntries state =
    sortOn
        (\e -> (accountingDate e, entryId e))
        (findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state))


postedEntries :: BookState -> [JournalEntry]
postedEntries state = sortOn (\e -> (accountingDate e, entryId e)) (findPostedEntries (bookLedger state))


accountOf :: BookState -> JournalLine -> Maybe Account
accountOf state line = findAccount (lineAccount line) (bookChart state)


counterpartyNameOf :: BookState -> JournalLine -> Maybe Text
counterpartyNameOf state line =
    counterpartyName . counterpartyContent
        <$> (lineCounterparty line >>= flip findCounterparty (bookCounterparties state))


attachedTo :: SubjectEvidenceStatus -> [EvidenceId]
attachedTo = \case
    Evidenced ids -> ids
    _ -> []
