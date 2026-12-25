-- | 帳簿の作成・取引の記録・仕訳の取消の入力欄の画面（FR-MST-008）。
module Interface.Forms.Book
    ( bookForm
    , recoveryForm
    , transactionForm
    , reversalForm
    )
where

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Book.CreateBook (bookFieldLabel, createBookTitle)
import Interface.Catalog.Book.Recovery (recoveryFieldLabel, recoveryMismatchText, recoveryTitle)
import Interface.Catalog.Journal.ReverseJournal (reversalFieldLabel, reverseJournalTitle)
import Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    )
import Interface.Controller.Book.CreateBook (BookField, bookUseCase)
import Interface.Controller.Book.Recovery (RecoveryField, recoveryConfirmed)
import Interface.Controller.Form (Form)
import Interface.Controller.Journal.ReverseJournal (ReversalField, reversalUseCase)
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionUseCase
    )
import Interface.Forms.Definition
import Interface.Presenter.Book.CreateBook (presentCreatedBook)
import Interface.Presenter.Journal.ReverseJournal (presentReversed)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Transaction.RecordTransaction (presentRecorded)


bookForm :: FormDefinition BookField
bookForm =
    (masterDefinition createBookTitle bookFieldLabel presentCreatedBook bookUseCase) {
        definedActivity = CreatingBook
        }


-- | 復旧コードの控えを確かめる画面。確かめられたら、帳簿の作成を送る。
recoveryForm :: RecoveryCode -> RecoveryCheck -> Form BookField -> FormDefinition RecoveryField
recoveryForm code check book =
    FormDefinition {
        definedTitle = recoveryTitle
        , definedActivity = CreatingBook
        , definedLabel = \lang -> recoveryFieldLabel lang check
        , definedLookup = const Nothing
        , definedAttempt = \lang form ->
            if recoveryConfirmed check code form
                then PrepareThen code book
                else Decline (Notice Failed [recoveryMismatchText lang])
        }


transactionForm :: FormDefinition TransactionField
transactionForm =
    (masterDefinition recordTransactionTitle transactionFieldLabel presentRecorded transactionUseCase) {
        definedActivity = RecordingTransaction
        , definedLookup = \case
            CounterpartyField -> Just Counterparties
            _ -> Nothing
        }


reversalForm :: FormDefinition ReversalField
reversalForm =
    (masterDefinition reverseJournalTitle reversalFieldLabel presentReversed reversalUseCase) {
        definedActivity = ReversingJournal
        }
