-- | 経済的事実の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Fact (factWrite) where

import Application.Command.Fact.ConfirmFact (confirmFact)
import Application.Command.Fact.DiscardDraftFact (discardDraftFact)
import Application.Command.Fact.EditDraftFact (editDraftFact)
import Application.Command.Fact.LinkFacts (linkFacts)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Fact.RevokeFactLink (revokeFactLink)
import Application.Port.Fact.ConfirmFact (ConfirmFactResponse (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactResponse (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactResponse (..))
import Application.Port.Fact.LinkFacts (LinkFactsResponse (..))
import Application.Port.Fact.RetractFact (RetractFactResponse (..))
import Application.Port.Fact.ReviseFact (ReviseFactResponse (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Fact
import Interface.Controller.Book.Operate.Write


factWrite :: FactOperation -> Write
factWrite = \case
    ConfirmFactOp r -> Write (with confirmFact r) FactConfirmed (pure . responseConfirmedFact) none
    DiscardDraftFactOp r -> Write (with discardDraftFact r) FactDiscarded (pure . responseDiscardedFact) none
    EditDraftFactOp r -> Write (with editDraftFact r) FactEdited (pure . responseEditedFact) none
    ReviseFactOp r ->
        Write (with reviseFact r) FactRevised (\x -> responseRevisedFact x : responseStaleDecisions x) none
    RetractFactOp r ->
        Write
            (with retractFact r)
            FactRetracted
            (\x -> responseRetractedFact x : responseRetractStaleDecisions x)
            none
    LinkFactsOp r -> Write (with linkFacts r) FactsLinked (pure . responseFactLink) none
    RevokeFactLinkOp r -> Write (with revokeFactLink r) FactLinkRevoked (pure . responseRevokedFactLink) none
