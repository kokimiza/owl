{- | プレゼンター：仕訳帳（読み取りモデル 'Query.FinancialView.journalBook'）。

見出し・借方／貸方科目と金額・取引先・摘要・税区分・証憑・状態を前面に出し、
短縮 ID は明細ペインの補助情報に回す。絞り込み・件数・合計もここで示す。
-}
module Interface.Presenter.Journal.JournalList
    ( RowView (..)
    , JournalScreen (..)
    , journalRows
    , presentJournal
    , groupDigits
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookState, bookLedger)
import Domain.Ledger.Journal (EntryStatus (..), Origin (..))
import Domain.Management.Tags (LineTax (..), TaxTreatment (..))
import Domain.Shared.Text (isBlank)
import Interface.Catalog.Journal.JournalList
import Interface.Catalog.Keys (hintParts, journalKeys)
import Interface.Catalog.Language (Language)
import Interface.Controller.Keys (keyHints)
import Query.FinancialView
    ( BookLine (..)
    , JournalBookRow (..)
    , filterJournalBook
    , journalBook
    , journalTotals
    )


-- | 一覧の 1 行。@rowRef@ は取消・確定の対象に使う短縮 ID（画面には出さない）。
data RowView = RowView {
    rowRef :: Text
    , rowCells :: [Text]
    , rowDetail :: [Text]
    , rowDraft :: Bool
    }
    deriving stock (Eq, Show)


-- | 仕訳帳の画面：題・枠の名前・見出し・要約・空のときの案内・操作の案内・行・明細の題。
data JournalScreen = JournalScreen {
    screenTitle :: Text
    , screenLabel :: Text
    , screenHeader :: [Text]
    , screenSummary :: Text
    , screenEmpty :: Text
    , screenHelp :: [Text]
    , screenRows :: [RowView]
    , screenDetailTitle :: Text
    }
    deriving stock (Eq, Show)


presentJournal :: Language -> Maybe Text -> Text -> BookState -> JournalScreen
presentJournal lang name query state =
    JournalScreen
        (maybe appTitle bookTitle name)
        (say JournalLabel)
        (journalHeader lang)
        (say (SummaryText count (groupDigits debitTotal) (groupDigits creditTotal)))
        (if isBlank query then say NoEntriesYet else say EmptyFiltered)
        (hintParts (keyHints (journalKeys lang)))
        rows
        (say DetailTitle)
    where
        say = journalText lang
        bookRows = filterJournalBook query (journalBook state)
        (count, debitTotal, creditTotal) = journalTotals bookRows
        rows = map (toView lang state) bookRows


journalRows :: Language -> Text -> BookState -> [RowView]
journalRows lang query state = map (toView lang state) (filterJournalBook query (journalBook state))


toView :: Language -> BookState -> JournalBookRow -> RowView
toView lang state row =
    RowView
        ref
        [ T.show (bookDate row)
        , accounts (bookDebitLines row)
        , groupDigits (bookTotal row)
        , accounts (bookCreditLines row)
        , groupDigits (bookCreditTotal row)
        , joined (bookCounterpartyNames row)
        , bookDescription row
        , taxLabel
        , evidenceLabel
        , say (StatusText (bookStatus row))
        ]
        (map lineDetailText (bookDebitLines row <> bookCreditLines row) <> relation <> [say (IdDetail ref)])
        (bookStatus row == Draft)
    where
        say = journalText lang
        ref = displayEntryIn (bookLedger state) (bookEntry row)
        display = displayEntryIn (bookLedger state)
        accounts lines' =
            joined
                [ bookLineAccountName line
                    <> maybe mempty (\sub -> say JoinedSeparator <> sub) (bookLineSubaccountName line)
                | line <- lines'
                ]
        joined values
            | null values = say NoValue
            | otherwise = T.intercalate (say JoinedSeparator) values
        -- 一覧の税区分は取引を代表する課税明細のもの。現金・売掛金などの
        -- 対象外明細を先に拾って「未設定／対象外」にしない。課税がなければ
        -- 設定済みの区分、どれもなければ未設定。
        taxLabel =
            let
                taxes =
                    nubOrd
                        ( mapMaybe
                            bookLineTax
                            (bookDebitLines row <> bookCreditLines row)
                        )
                taxable =
                    [ tax
                    | tax <- taxes
                    , lineTaxTreatment tax `elem` [Taxable10, Taxable8]
                    ]
            in
                case taxable <> taxes of
                    [] -> taxText lang Nothing
                    representative : _ ->
                        T.intercalate
                            (say JoinedSeparator)
                            (map (taxText lang . Just) (nubOrd (representative : taxable)))
        evidenceLabel
            | bookEvidenceCount row > 0 = say (EvidenceCount (bookEvidenceCount row))
            | bookWaived row = say EvidenceWaived
            | otherwise = say EvidenceNone
        lineDetailText line =
            say
                ( LineDetail
                    (say (SideName (bookLineSide line)))
                    ( bookLineAccountCode line
                        <> say JoinedSeparator
                        <> bookLineAccountName line
                        <> maybe mempty (\sub -> say JoinedSeparator <> sub) (bookLineSubaccountName line)
                    )
                    (groupDigits (bookLineAmount line))
                    (taxText lang (bookLineTax line))
                    (groupDigits (bookLineTaxAmount line))
                    (fromMaybe (say NoValue) (bookLineDepartment line))
                    (fromMaybe (say NoValue) (bookLineCounterparty line))
                    (maybe (say NoValue) T.show (bookLineDueDate line))
                    (fromMaybe mempty (bookLineMemo line))
                )
        relation = case (bookReversedBy row, bookOrigin row) of
            (Just r, _) -> [say (ReversedBy (display r))]
            (Nothing, ReversalOf e _) -> [say (Reverses (display e))]
            (Nothing, ScheduledReversalOf e) -> [say (TakesBack (display e))]
            (Nothing, CorrectionOf e _ _) -> [say (Corrects (display e))]
            (Nothing, AdjustmentOf e _) -> [say (Adjusts (display e))]
            _ -> []
