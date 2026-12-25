-- | 仕訳が指す判断と資源が、帳簿にあって使えるかの検証。
module Domain.Book.References
    ( validatePlannedResources
    , validateJournalReferences
    )
where

import Domain.Book.Command
import Domain.Book.State hiding (hasAnyTransaction, hasTransaction, recordTransaction)
import Domain.Event
import Domain.Shared.Ref (EntityRef (..))

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


validatePlannedResources :: BookState -> [DomainEvent] -> Either [BookError] ()
validatePlannedResources state events =
    case [ JournalResourceUnavailable i
         | JournalEvent event <- events
         , entry <- case event of
            Journal.JournalDrafted drafted -> [drafted]
            Journal.JournalDraftEdited edited -> [edited]
            _ -> []
         , line <- Journal.journalLines entry
         , Just i <- [Journal.lineResource line]
         , not (entityExists (RefResource i) state)
         ] of
        [] -> Right ()
        errors -> Left errors


validateJournalReferences :: BookState -> Journal.JournalCommand -> Either [BookError] ()
validateJournalReferences state command = case problems of
    [] -> Right ()
    errors -> Left errors
    where
        problems = case command of
            Journal.CreateDraft _ input -> inputErrors input
            Journal.Adjust _ input -> inputErrors input
            Journal.Correct _ _ input -> inputErrors input
            Journal.AddLine _ line -> resourceErrors [Journal.liResource line]
            Journal.EditLine _ _ line -> resourceErrors [Journal.liResource line]
            Journal.Post i _ -> maybe [] (decisionErrors . Journal.origin) (Journal.findEntry i (bookLedger state))
            _ -> []
        inputErrors input =
            decisionErrors (Journal.diOrigin input)
                <> resourceErrors (map Journal.liResource (Journal.diLines input))
        decisionErrors source =
            [ JournalDecisionUnavailable i
            | i <- Journal.originDecisions source
            , fmap Decision.decisionStatus (Decision.findDecision i (bookDecisions state))
                /= Just Decision.Confirmed
            ]
        resourceErrors ids = [JournalResourceUnavailable i | Just i <- ids, not (entityExists (RefResource i) state)]
