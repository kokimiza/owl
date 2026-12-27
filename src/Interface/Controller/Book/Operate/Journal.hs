-- | 仕訳の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Journal (journalWrite) where

import Application.Command.Journal.AddJournalLine (addJournalLine)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Application.Command.Journal.DistinguishEntries (distinguishEntries)
import Application.Command.Journal.EditJournalHeader (editJournalHeader)
import Application.Command.Journal.EditJournalLine (editJournalLine)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.PostValidDrafts (postValidDrafts)
import Application.Command.Journal.RemoveJournalLine (removeJournalLine)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Port.Journal.AddJournalLine (AddJournalLineResponse (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalResponse (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalResponse (..))
import Application.Port.Journal.DistinguishEntries (DistinguishEntriesResponse (..))
import Application.Port.Journal.EditJournalHeader (EditJournalHeaderResponse (..))
import Application.Port.Journal.EditJournalLine (EditJournalLineResponse (..))
import Application.Port.Journal.PostJournal (PostJournalResponse (..))
import Application.Port.Journal.PostValidDrafts (PostValidDraftsResponse (..))
import Application.Port.Journal.RemoveJournalLine (RemoveJournalLineResponse (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalResponse (..))
import Interface.Catalog.Cli.Operation (Done (..), draftsRemainingText)
import Interface.Catalog.Language (Language)
import Interface.Cli.Operation.Type.Journal
import Interface.Controller.Book.Operate.Write


journalWrite :: Language -> JournalOperation -> Write
journalWrite lang = \case
    CreateDraftJournalOp r -> Write (with createDraftJournal r) DraftCreated (pure . responseDraftEntry) none
    EditJournalHeaderOp r -> Write (with editJournalHeader r) HeaderEdited (pure . responseEditedEntry) none
    AddJournalLineOp r -> Write (with addJournalLine r) LineAdded (pure . responseAddedLine) none
    EditJournalLineOp r -> Write (with editJournalLine r) LineEdited (pure . responseEditedLine) none
    RemoveJournalLineOp r -> Write (with removeJournalLine r) LineRemoved (pure . responseRemovedLine) none
    DiscardDraftJournalOp r -> Write (with discardDraftJournal r) DraftDiscarded (pure . responseDiscardedEntry) none
    PostJournalOp r -> Write (with postJournal r) Posted (pure . responsePostedEntry) none
    DistinguishEntriesOp r -> Write (with distinguishEntries r) Distinguished responseDistinguished none
    PostValidDraftsOp r ->
        Write
            (with postValidDrafts r)
            DraftsPosted
            responsePostedDrafts
            ( \_ x -> [draftsRemainingText lang (responseRemainingDrafts x) | not (null (responseRemainingDrafts x))]
            )
    ReverseJournalOp r ->
        Write
            (with reverseJournal r)
            Reversed
            (\x -> responseReversal x : responseCancelledClearings x)
            none
