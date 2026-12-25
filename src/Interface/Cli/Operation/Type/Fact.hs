-- | 経済的事実の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Fact (FactOperation (..)) where

import Application.Port.Fact.ConfirmFact (ConfirmFactRequest (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactRequest (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactRequest (..))
import Application.Port.Fact.LinkFacts (LinkFactsRequest (..))
import Application.Port.Fact.RetractFact (RetractFactRequest (..))
import Application.Port.Fact.ReviseFact (ReviseFactRequest (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkRequest (..))


data FactOperation
    = ConfirmFactOp ConfirmFactRequest
    | DiscardDraftFactOp DiscardDraftFactRequest
    | EditDraftFactOp EditDraftFactRequest
    | ReviseFactOp ReviseFactRequest
    | RetractFactOp RetractFactRequest
    | LinkFactsOp LinkFactsRequest
    | RevokeFactLinkOp RevokeFactLinkRequest
    deriving stock (Eq, Show)
