{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 判断の確定と、その仕訳の作成。
module Domain.Decision.Confirmation
    ( confirmDecision
    , planJournal
    , draftFrom
    )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Domain.Decision.Change (validateErrorAssessments)
import Domain.Decision.Context
import Domain.Decision.Proposal
import Domain.Decision.Record
import Domain.Decision.State
import Domain.Shared.Validation

import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


confirmDecision
    :: DecisionContext
    -> AccountingDecision
    -> Maybe JournalTarget
    -> Either [DecisionError] [DecisionEffect]
confirmDecision context decision target = do
    _ <- toEither (check (ref == decisionPolicy decision) DecisionBasisChanged)
    -- 提案の後に評価が置き換えられていれば、受け取った確定でも断る。誤謬でないものの訂正を残さない
    _ <- toEither (validateErrorAssessments context input)
    -- 受け取った判断の後に、もとの事実が訂正・取消されていてもよい。警告で知らせる（CHK-DEC-02）
    unless received $ do
        current <- toEither (validateSubjects context (inputSubjects input))
        toEither (check (current == decisionBasedOn decision) DecisionBasisChanged)
    journals <- case (decisionOutcome decision, target) of
        (NoPosting _, Nothing) -> Right []
        (NoPosting _, Just _) -> Left [UnexpectedJournalTarget]
        (Postings _ _, Nothing) -> Left [MissingJournalTarget]
        (Postings _ (Just _), Just journalTarget)
            | not (targetPost journalTarget) -> Left [AmendmentRequiresPosting]
        (Postings lines' amends, Just journalTarget) -> planJournal context decision journalTarget lines' amends
    pure (DecisionChanged (DecisionConfirmed (decisionId decision)) : map DecisionJournal journals)
    where
        input = decisionInput decision
        ref = Policy.versionRef <$> policyFor context input
        received = Journal.occasion (decisionPostingContext context) == Journal.Receiving


planJournal
    :: DecisionContext
    -> AccountingDecision
    -> JournalTarget
    -> NonEmpty Journal.LineInput
    -> Maybe Amends
    -> Either [DecisionError] [Journal.JournalEvent]
planJournal context decision target lines' (Just amends) = case amends of
    AmendsByAdjustment root ->
        posted (Journal.Adjust i (draftFrom decision target lines' (Journal.AdjustmentOf root sources)))
    AmendsByCorrection root -> case decisionReason decision of
        -- 訂正の判断は理由なしに提案できない（'proposeDecision'）。記録に欠けていれば確定しない
        PolicyRoutine -> Left [DecisionReasonRequired]
        StatedReason reason ->
            posted
                ( Journal.Correct
                    (targetReversals target)
                    i
                    (draftFrom decision target lines' (Journal.CorrectionOf root reason sources))
                )
    where
        posted command = first (map DecisionPostingError) (Journal.decide posting command ledger)
        posting = postingFor context decision
        ledger = decisionLedger context
        i = targetEntry target
        sources = decisionId decision :| []
planJournal context decision target lines' Nothing = first (map DecisionPostingError) $ do
    drafts <- Journal.decide posting (Journal.CreateDraft i draft) ledger
    let
        drafted = foldl' Journal.applyEvent ledger drafts
    case Journal.findEntry i drafted of
        Nothing -> Left [Journal.EntryNotFound i]
        Just entry -> case Journal.validatePostingLines posting entry of
            [] ->
                if targetPost target
                    then (drafts <>) <$> Journal.decide posting (Journal.Post i []) drafted
                    else Right drafts
            violations -> Left violations
    where
        posting = postingFor context decision
        ledger = decisionLedger context
        i = targetEntry target
        draft = draftFrom decision target lines' (Journal.FromDecisions (decisionId decision :| []))


-- | 判断とその仕訳を一度に決めるので、判断に留めた版が、確定する人の見た版である。
postingFor :: DecisionContext -> AccountingDecision -> Journal.PostingContext
postingFor context decision =
    (decisionPostingContext context) {Journal.policyOfDecision = const (decisionPolicy decision)}


draftFrom
    :: AccountingDecision
    -> JournalTarget
    -> NonEmpty Journal.LineInput
    -> Journal.Origin
    -> Journal.DraftInput
draftFrom decision target lines' source =
    Journal.DraftInput {
        Journal.diKind = targetKind target
        , Journal.diDate = inputEffectiveOn (decisionInput decision)
        , Journal.diDescription = targetDescription target
        , Journal.diLines = toList lines'
        , Journal.diOrigin = source
        , Journal.diPostingKey =
            Just (fromMaybe (Journal.decisionPostingKey (decisionId decision)) (targetPostingKey target))
        , Journal.diReversal = targetReversalPlan target
        }
