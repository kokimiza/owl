-- | 仕訳の由来（判断・事実・証憑）
module Query.Export.Origin
    ( originFacts
    , originEvidence
    )
where

import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, bookDecisions)
import Domain.Decision (DecisionId, decisionFactIds, findDecision)
import Domain.Ledger.Journal (JournalEntry, JournalLine, entryId, lineNo)
import Domain.Shared.Id (Id (..), Kind (..), LineId (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Evidence qualified as Evidence


-- | 判断の根拠の事実（判断が記録した版の対象と、対象に挙げた事実）。
originFacts :: BookState -> [DecisionId] -> [Id 'KFact]
originFacts state decisions =
    Set.toList (foldMap decisionFactIds (mapMaybe (`findDecision` bookDecisions state) decisions))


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
