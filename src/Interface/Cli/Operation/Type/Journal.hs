-- | 仕訳の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Journal (JournalOperation (..)) where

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


data JournalOperation
    = CreateDraftJournalOp CreateDraftJournalRequest
    | EditJournalHeaderOp EditJournalHeaderRequest
    | AddJournalLineOp AddJournalLineRequest
    | EditJournalLineOp EditJournalLineRequest
    | RemoveJournalLineOp RemoveJournalLineRequest
    | DiscardDraftJournalOp DiscardDraftJournalRequest
    | PostJournalOp PostJournalRequest
    | DistinguishEntriesOp DistinguishEntriesRequest
    | PostValidDraftsOp PostValidDraftsRequest
    | ReverseJournalOp ReverseJournalRequest
    deriving stock (Eq, Show)
