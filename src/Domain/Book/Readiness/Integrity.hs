-- | 帳簿の整合の点検。
module Domain.Book.Readiness.Integrity
    ( integrityChecks
    , requiredEvidence
    )
where

import Data.Foldable (toList)

import Data.Map.Strict qualified as Map

import Domain.Book.Readiness.Input
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


integrityChecks :: DateRange -> ReadinessState -> [CheckResult]
integrityChecks range state =
    [ checkRefs
        "CHK-INT-01"
        Error
        hasPosted
        [RefJournal (Journal.entryId entry) | entry <- scoped, not (null (Journal.validateBalance entry))]
    , checkRefs
        "CHK-INT-02"
        Error
        hasPosted
        [ RefLine (LineId (Journal.entryId entry) (Journal.lineNo line))
        | entry <- scoped
        , line <- Journal.journalLines entry
        , not
            (maybe False Account.postable (Account.findAccount (Journal.lineAccount line) (readinessChart state)))
        ]
    , mkCheckResult
        "CHK-INT-03"
        Error
        [Finding refs | refs <- references, not (all (readinessReferenceExists state) refs)]
    , checkRefs
        "CHK-INT-07"
        Error
        (not (Map.null reversals))
        ( [ RefJournal entry
          | (entry, versions) <- Map.toList reversals
          , length versions /= 1 || not (validReversal entry versions)
          ]
            <> strayTakedowns
        )
    , checkRefs
        "CHK-INT-08"
        Error
        (not (Map.null keys))
        [RefJournal entry | entries <- Map.elems keys, length entries > 1, entry <- entries]
    ]
    where
        ledger = readinessLedger state
        scoped = inScopeEntries range Journal.findPostedEntries state
        hasPosted = not (null scoped)
        references =
            Evidence.activeEvidenceReferences (readinessEvidence state)
                <> [ RefFact (Fact.factId fact) : map RefObservation observations
                   | fact <- Fact.allFacts (readinessFacts state)
                   , Fact.Observed ids <- [Fact.factOrigin fact]
                   , let
                        observations = foldr (:) [] ids
                   ]
                <> [ [RefFact (Fact.factLinkFrom link), RefFact (Fact.factLinkTo link)]
                   | link <- Fact.activeFactLinks (readinessFacts state)
                   ]
                <> [ RefDecision (Decision.decisionId decision)
                        : foldr (:) [] (Decision.inputSubjects (Decision.decisionInput decision))
                   | decision <- Decision.allDecisions (readinessDecisions state)
                   , Decision.decisionStatus decision == Decision.Confirmed
                   ]
                <> concatMap journalReferences scoped
        journalReferences entry =
            [ [RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)), RefResource resource]
            | line <- Journal.journalLines entry
            , Just resource <- [Journal.lineResource line]
            ]
                <> [ RefJournal (Journal.entryId entry) : basis
                   | let
                        basis =
                            map RefJournal (toList (Journal.originEntry (Journal.origin entry)))
                                <> map RefDecision (Journal.originDecisions (Journal.origin entry))
                   , not (null basis)
                   ]
        keys =
            Map.fromListWith
                (<>)
                [ (key, [Journal.entryId entry])
                | entry <- Journal.findActiveEntries ledger
                , Just key <- [Journal.postingKey entry]
                ]
        reversals =
            Map.fromListWith
                (<>)
                [ (entry, [reversal])
                | reversal <- Journal.findPostedEntries ledger
                , Journal.ReversalOf entry _ <- [Journal.origin reversal]
                ]
        validReversal entry [reversal] = case Journal.findEntry entry ledger of
            Just original ->
                Journal.entryStatus original == Journal.Posted
                    && Journal.entryKind original /= Journal.Reversal
                    && Journal.reversedBy original == Just (Journal.entryId reversal)
                    && Journal.accountingDate reversal >= Journal.accountingDate original
            Nothing -> False
        validReversal _ _ = False
        -- 取り消した仕訳の、確定した期首の取崩し。別々の端末の記録を合わせたときに生じうる（MG13）
        strayTakedowns =
            [ RefJournal (Journal.entryId takedown)
            | (original, takedown) <- Map.toList (Journal.scheduledReversals ledger)
            , Journal.entryStatus takedown == Journal.Posted
            , maybe True (not . Journal.isActive) (Journal.findEntry original ledger)
            ]


requiredEvidence :: DateRange -> ReadinessState -> [EntityRef]
requiredEvidence range state =
    [ RefFact (Fact.factId fact)
    | fact <- Fact.allFacts (readinessFacts state)
    , Fact.factStatus fact == Fact.Confirmed
    , Fact.Manual _ <- [Fact.factOrigin fact]
    , containsDay range (factDate fact)
    , Policy.requiresManualFactEvidence (rule (factDate fact))
    ]
        <> [ RefJournal (Journal.entryId entry)
           | entry <- inScopeEntries range Journal.findPostedEntries state
           , required entry (rule (Journal.accountingDate entry))
           ]
    where
        rule date =
            Policy.evidenceRule
                ( maybe
                    Policy.defaultPolicyContent
                    Policy.versionContent
                    (Policy.applicablePolicy date (readinessPolicies state))
                )
        required entry policy = case Journal.origin entry of
            Journal.Manual _ -> Policy.requiresManualJournalEvidence policy
            Journal.OpeningBalance _ -> Policy.requiresOpeningEvidence policy
            _ -> False
