-- | 仕訳帳：仕訳ごとの借方・貸方の明細と、その絞り込み・合計
module Query.FinancialView.JournalBook
    ( BookLine (..)
    , JournalBookRow (..)
    , bookLineOf
    , journalBook
    , journalBookIn
    , filterJournalBook
    , journalTotals
    , representativeTaxes
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookManagement, bookOffices)
import Domain.Book.Account (Side (..), code, findSubaccount, name, subaccountName)
import Domain.Book.EntryEvidence (deriveEntryEvidence)
import Domain.Evidence (EvidenceId, SubjectEvidenceStatus (..))
import Domain.Ledger.Journal
    ( EntryId
    , EntryStatus (..)
    , JournalEntry
    , JournalLine
    , Origin (..)
    , accountingDate
    , creditTotal
    , debitTotal
    , description
    , entryId
    , entryStatus
    , journalLines
    , lineAccount
    , lineAmount
    , lineDueDate
    , lineMemo
    , lineNo
    , lineSide
    , lineSubaccount
    , origin
    , reversedBy
    )
import Domain.Management
    ( departmentContent
    , departmentName
    , effectiveTags
    , findDepartment
    )
import Domain.Management.Tags
    ( LineTax (..)
    , mayCarryTax
    , tagDepartment
    , tagOffice
    , tagTax
    , taxAmountOf
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Reporting (ReportBasis (..))
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Text (isBlank)
import Query.FinancialView.Common


-- 仕訳帳 ------------------------------------------------------------------

data BookLine = BookLine {
    bookLineNo :: Int
    , bookLineSide :: Side
    , bookLineAccountCode :: Text
    , bookLineAccountName :: Text
    , bookLineSubaccountName :: Maybe Text
    , bookLineAmount :: Integer
    , bookLineCounterparty :: Maybe Text
    , bookLineDepartment :: Maybe Text
    , bookLineOffice :: Maybe Text
    , bookLineTax :: Maybe LineTax
    , bookLineTaxAmount :: Maybe Integer
    -- ^ 消費税の記録がないか、税額が未確認なら 'Nothing'
    , bookLineDueDate :: Maybe Day
    , bookLineMemo :: Maybe Text
    }
    deriving stock (Eq, Show)


data JournalBookRow = JournalBookRow {
    bookEntry :: EntryId
    , bookDate :: Day
    , bookDescription :: Text
    , bookStatus :: EntryStatus
    , bookDebitLines :: [BookLine]
    , bookCreditLines :: [BookLine]
    , bookCounterpartyNames :: [Text]
    , bookRepresentativeTaxes :: [LineTax]
    -- ^ 取引を代表する税区分。なければ空。
    , bookEvidenceCount :: Int
    , bookEvidenceIds :: [EvidenceId]
    , bookWaived :: Bool
    , bookTotal :: Integer
    , bookCreditTotal :: Integer
    , bookOrigin :: Origin
    , bookReversedBy :: Maybe EntryId
    }
    deriving stock (Eq, Show)


bookLineOf :: BookState -> JournalEntry -> JournalLine -> BookLine
bookLineOf state entry line =
    BookLine
        (lineNo line)
        (lineSide line)
        (maybe mempty code account)
        (maybe mempty name account)
        ( subaccountName
            <$> (lineSubaccount line >>= \sub -> findSubaccount (lineAccount line) sub (bookChart state))
        )
        amount
        (counterpartyNameOf state line)
        ( departmentName . departmentContent
            <$> (tagDepartment tags >>= flip findDepartment (bookManagement state))
        )
        (officeName . officeContent <$> (tagOffice tags >>= flip findOffice (bookOffices state)))
        (tagTax tags)
        (tagTax tags >>= (`taxAmountOf` amount))
        (lineDueDate line)
        (lineMemo line)
    where
        account = accountOf state line
        amount = minor (toMoney (lineAmount line))
        tags = effectiveTags (bookManagement state) entry line


-- | 期間の仕訳（会計日・ID の順）。下書きは、含めると言われたときだけ含める。
journalBookIn :: DateRange -> ReportBasis -> BookState -> [JournalBookRow]
journalBookIn range basis =
    sortOn (\row -> (bookDate row, bookEntry row)) . filter wanted . journalBook
    where
        wanted row = containsDay range (bookDate row) && (basis == IncludingDrafts || bookStatus row /= Draft)


journalBook :: BookState -> [JournalBookRow]
journalBook state = map rowOf (allEntries state)
    where
        evidenceOf = deriveEntryEvidence state
        rowOf entry =
            JournalBookRow
                (entryId entry)
                (accountingDate entry)
                (description entry)
                (entryStatus entry)
                [bookLineOf state entry line | line <- journalLines entry, lineSide line == Debit]
                [bookLineOf state entry line | line <- journalLines entry, lineSide line == Credit]
                (nubOrd (mapMaybe (counterpartyNameOf state) (journalLines entry)))
                ( representativeTaxes
                    [ tax
                    | line <- journalLines entry
                    , Just tax <- [tagTax (effectiveTags (bookManagement state) entry line)]
                    ]
                )
                (length attached)
                attached
                (case evidence of Waived _ _ -> True; _ -> False)
                (debitTotal entry)
                (creditTotal entry)
                (origin entry)
                (reversedBy entry)
            where
                evidence = evidenceOf entry
                attached = attachedTo evidence


{- | 取引を代表する税区分。課税の明細があれば、そのすべて。なければ、設定した区分の最初の一つ。
現金・売掛金などの対象外の明細を先に拾って、課税の取引を対象外と見せない。
-}
representativeTaxes :: [LineTax] -> [LineTax]
representativeTaxes taxes = case filter (mayCarryTax . lineTaxTreatment) taxes of
    [] -> take 1 taxes
    taxable -> nubOrd taxable


-- | 摘要・科目・取引先・部門・日付への部分一致（英字の大小は区別しない）。
filterJournalBook :: Text -> [JournalBookRow] -> [JournalBookRow]
filterJournalBook query rows
    | isBlank query = rows
    | otherwise = filter matches rows
    where
        needle = T.toCaseFold (T.strip query)
        matches row = needle `T.isInfixOf` T.toCaseFold (searchable row)
        searchable row =
            T.unwords
                ( [T.show (bookDate row), bookDescription row]
                    <> bookCounterpartyNames row
                    <> concatMap lineText (bookDebitLines row <> bookCreditLines row)
                )
        lineText line =
            [ bookLineAccountCode line
            , bookLineAccountName line
            , fromMaybe mempty (bookLineSubaccountName line)
            , fromMaybe mempty (bookLineDepartment line)
            , fromMaybe mempty (bookLineMemo line)
            ]


-- | 件数・借方合計・貸方合計。
journalTotals :: [JournalBookRow] -> (Int, Integer, Integer)
journalTotals rows =
    (length rows, sum (map bookTotal rows), sum (map bookCreditTotal rows))
