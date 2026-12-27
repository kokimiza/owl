-- | 取引の記録と仕訳の構文。
module Interface.Cli.Operation.Journal
    ( journalOperation
    , openingOperation
    , postOperation
    , reverseOperation
    , transactionOption
    , addOperation
    , transactionLine
    )
where

import Control.Monad (guard)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Journal.AddJournalLine (AddJournalLineRequest (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalRequest (..))
import Application.Port.Journal.DistinguishEntries (DistinguishEntriesRequest (..))
import Application.Port.Journal.EditJournalHeader (EditJournalHeaderRequest (..))
import Application.Port.Journal.EditJournalLine (EditJournalLineRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.PostValidDrafts (PostValidDraftsRequest (..))
import Application.Port.Journal.RemoveJournalLine (RemoveJournalLineRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Input (LineRequest (..))
import Domain.Ledger.JournalEntry (EntryKind (..))
import Interface.Catalog.Token
    ( listSeparator
    , sideTokens
    , tokenOf
    , transactionFieldSeparator
    , transactionLineSeparator
    )
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word
import Interface.Controller.Form (yesNo)
import Interface.Controller.Management.LineTag (tagRequestText)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


{- | @owl journal new --date --desc --line … --reason | edit JE --date --desc | add-line JE --line |
edit-line JE/n --line | remove-line JE/n | discard JE | distinct JE JE… --reason@（FR-JNL-007）
-}
journalOperation :: [String] -> Maybe (FilePath, Operation)
journalOperation args = do
    (book, a) <- parsed [] ["--line"] ["--date", "--desc", "--reason", "--reverse-on"] args
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    guard (isNothing reverseOn || positional a == ["new"])
    lines' <- traverse lineOf (many "--line" a)
    let
        one = case lines' of
            [l] -> Just l
            _ -> Nothing
    fmap (book,) $ case positional a of
        ["new"] ->
            OnJournal . CreateDraftJournalOp
                <$> ( CreateDraftJournalRequest Regular
                        <$> day "--date" a
                        <*> required "--desc" a
                        <*> pure lines'
                        <*> required "--reason" a
                        <*> pure reverseOn
                    )
        ["edit", entry] ->
            OnJournal . EditJournalHeaderOp
                <$> (EditJournalHeaderRequest (T.pack entry) <$> day "--date" a <*> required "--desc" a)
        ["add-line", entry] -> OnJournal . AddJournalLineOp . AddJournalLineRequest (T.pack entry) <$> one
        ["edit-line", line] -> OnJournal . EditJournalLineOp . EditJournalLineRequest (T.pack line) <$> one
        ["remove-line", line] -> Just (OnJournal (RemoveJournalLineOp (RemoveJournalLineRequest (T.pack line))))
        ["discard", entry] -> Just (OnJournal (DiscardDraftJournalOp (DiscardDraftJournalRequest (T.pack entry))))
        "distinct" : entries@(_ : _ : _) ->
            OnJournal . DistinguishEntriesOp . DistinguishEntriesRequest (map T.pack entries)
                <$> required "--reason" a
        _ -> Nothing


-- | @owl opening --date <日> --line … --reason@：開始残高の下書き仕訳（FR-BOOK-004）。確定は @owl post@。
openingOperation :: [String] -> Maybe (FilePath, Operation)
openingOperation args = do
    (book, a) <- parsed [] ["--line"] ["--date", "--desc", "--reason"] args
    guard (null (positional a))
    lines' <- traverse lineOf (many "--line" a)
    guard (not (null lines'))
    on <- day "--date" a
    reason <- required "--reason" a
    pure
        ( book
        , OnJournal
            ( CreateDraftJournalOp
                (CreateDraftJournalRequest Opening on (fromMaybe reason (text "--desc" a)) lines' reason Nothing)
            )
        )


-- | @owl post <JE> [--ack-duplicate <JE>… --reason] | --all-valid [--period YYYY-MM]@（FR-JNL-*）
postOperation :: [String] -> Maybe (FilePath, Operation)
postOperation args = do
    (book, a) <- parsed ["--all-valid"] ["--ack-duplicate"] ["--period", "--reason"] args
    fmap (book,) $ case (positional a, flag "--all-valid" a, many "--ack-duplicate" a) of
        ([entry], False, []) -> Just (OnJournal (PostJournalOp (PostJournalRequest (T.pack entry) [] Nothing)))
        ([entry], False, acknowledged) ->
            OnJournal . PostJournalOp . PostJournalRequest (T.pack entry) acknowledged . Just
                <$> required "--reason" a
        ([], True, []) -> Just (OnJournal (PostValidDraftsOp (PostValidDraftsRequest (text "--period" a))))
        _ -> Nothing


-- | @owl reverse <JE> --date <日> --reason [--cascade]@（FR-COR-001, FR-COR-006）
reverseOperation :: [String] -> Maybe (FilePath, Operation)
reverseOperation args = do
    (book, a) <- parsed ["--cascade"] [] ["--date", "--reason"] args
    case positional a of
        [entry] ->
            (book,) . OnJournal . ReverseJournalOp
                <$> ( ReverseJournalRequest (T.pack entry)
                        <$> day "--date" a
                        <*> required "--reason" a
                        <*> pure (flag "--cascade" a)
                    )
        _ -> Nothing


-- | 取引の記録の入力欄に当たるオプション（欄の読めない値を示すときの名前にも使う）。
transactionOption :: TransactionField -> String
transactionOption = \case
    KindField -> "KIND"
    DateField -> "--date"
    DescriptionField -> "--desc"
    CounterpartyField -> "--counterparty"
    LinesField -> "--line"
    EvidenceField -> "--evidence"
    ClearingsField -> "--clear"
    TreatmentField -> "--treatment"
    ReasonField -> "--decision-reason"
    ManualReasonField -> "--reason"
    PostField -> "--draft"


{- | @owl add <種類> --date --desc --line … --treatment --reason [--counterparty] [--evidence]… [--clear]…
[--decision-reason] [--draft]@（FR-EVT-*、7.1）。明細は @owl journal@ と同じ書き方で、画面の明細表の列に並べ直す。
消込対象は画面の取引の入力欄と同じ書き方。
-}
addOperation :: [String] -> Maybe (FilePath, Operation)
addOperation args = do
    (book, a) <-
        parsed
            ["--draft"]
            ["--line", "--evidence", "--clear"]
            ["--date", "--desc", "--counterparty", "--treatment", "--reason", "--decision-reason"]
            args
    kind <- case positional a of
        [k] -> Just (T.pack k)
        _ -> Nothing
    lines' <- traverse (fmap transactionLine . lineOf) (many "--line" a)
    let
        single field = [(field, v) | Just v <- [text (transactionOption field) a]]
        joined field separator =
            [ (field, T.intercalate separator vs)
            | let
                vs = many (transactionOption field) a
            , not (null vs)
            ]
    pure
        ( book
        , RecordTransactionOp $
            (KindField, kind)
                : concatMap
                    single
                    [DateField, DescriptionField, CounterpartyField, TreatmentField, ReasonField, ManualReasonField]
                    <> [(LinesField, T.intercalate (T.singleton transactionLineSeparator) lines') | not (null lines')]
                    <> joined EvidenceField (T.singleton listSeparator)
                    <> joined ClearingsField (T.singleton transactionLineSeparator)
                    <> [(PostField, tokenOf yesNo (not (flag "--draft" a)))]
        )


-- | 明細を画面の明細表の列（貸借|科目|金額|補助科目|部門|税区分|税込税抜|税額|支払期日|取引先|摘要|分類）に並べる。
transactionLine :: LineRequest -> Text
transactionLine l =
    T.intercalate
        (T.singleton transactionFieldSeparator)
        [ tokenOf sideTokens (lrSide l)
        , lrAccount l
        , T.show (lrAmount l)
        , fromMaybe mempty (lrSubaccount l)
        , mempty
        , mempty
        , mempty
        , mempty
        , maybe mempty T.show (lrDueDate l)
        , fromMaybe mempty (lrCounterparty l)
        , mempty
        , T.intercalate (T.singleton listSeparator) (map tagRequestText (lrTags l))
        ]
