-- | 仕訳の由来（判断・事実・証憑）
module Query.Export.Origin
    ( originRelated
    , originDecisions
    , originFacts
    , originEvidence
    )
where

import Data.Foldable (toList)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, bookDecisions)
import Domain.Decision
    ( DecisionId
    , DecisionInput (..)
    , decisionBasedOn
    , decisionInput
    , findDecision
    )
import Domain.Ledger.Journal (EntryId, JournalEntry, JournalLine, Origin (..), entryId, lineNo)
import Domain.Shared.Id (Id (..), Kind (..), LineId (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Evidence qualified as Evidence


originRelated :: Origin -> Maybe EntryId
originRelated = \case
    ReversalOf entry _ -> Just entry
    CorrectionOf entry _ _ -> Just entry
    AdjustmentOf entry _ -> Just entry
    ScheduledReversalOf entry -> Just entry
    _ -> Nothing


originDecisions :: Origin -> [DecisionId]
originDecisions = \case
    FromDecisions decisions -> toList decisions
    CorrectionOf _ _ decisions -> toList decisions
    AdjustmentOf _ decisions -> toList decisions
    _ -> []


-- | 判断の根拠の事実（判断が記録した版の対象と、対象に挙げた事実）。
originFacts :: BookState -> [DecisionId] -> [Id 'KFact]
originFacts state decisions =
    Set.toList . Set.fromList $
        concat
            [ Map.keys (decisionBasedOn decision)
                <> [fact | RefFact fact <- toList (inputSubjects (decisionInput decision))]
            | decisionId' <- decisions
            , Just decision <- [findDecision decisionId' (bookDecisions state)]
            ]


-- | 仕訳・明細・判断・事実に有効に関連付けられた証憑（原本は含めない）。
originEvidence
    :: Map EntityRef [Evidence.EvidenceId]
    -> JournalEntry
    -> JournalLine
    -> [DecisionId]
    -> [Id 'KFact]
    -> [Evidence.EvidenceId]
originEvidence evidenceBySubject entry line decisions facts =
    Set.toList . Set.fromList $
        concatMap
            (\subject -> Map.findWithDefault [] subject evidenceBySubject)
            subjects
    where
        subjects =
            [ RefJournal (entryId entry)
            , RefLine (LineId (entryId entry) (lineNo line))
            ]
                <> map RefDecision decisions
                <> map RefFact facts
