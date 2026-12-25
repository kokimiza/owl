{- | 仕訳を裏付ける証憑（設計書 6.3、FR-EVD-004）。

証憑は、仕訳のほか、明細や、仕訳のもとになった判断・事実にも付く。どれか一つに付いていれば、仕訳は裏付けられている。
証憑を求めるかどうかは会計方針で決まり、締めの検査（CHK-EVD-03）も同じ判断を使う。
-}
module Domain.Book.EntryEvidence
    ( entryBasis
    , requiresFactEvidence
    , requiresEntryEvidence
    , deriveEntryEvidence
    , lacksEvidence
    )
where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Domain.Book.State
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


-- | 仕訳が拠って立つ記録：仕訳自身・明細・根拠の判断・判断のもとになった事実。
entryBasis :: Decision.DecisionState -> Journal.JournalEntry -> [EntityRef]
entryBasis decisions entry =
    RefJournal (Journal.entryId entry)
        : [ RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)) | line <- Journal.journalLines entry
          ]
            <> map RefDecision (Journal.originDecisions (Journal.origin entry))
            <> map RefFact (entryFacts decisions entry)


entryFacts :: Decision.DecisionState -> Journal.JournalEntry -> [Fact.FactId]
entryFacts decisions entry =
    Set.toList . foldMap Decision.decisionFactIds $
        mapMaybe (`Decision.findDecision` decisions) (Journal.originDecisions (Journal.origin entry))


-- | その日に適用する方針の、証憑の規則。
evidenceRuleOn :: Policy.PolicyState -> Day -> Policy.EvidenceRule
evidenceRuleOn policies day =
    Policy.evidenceRule
        (maybe Policy.defaultPolicyContent Policy.versionContent (Policy.applicablePolicy day policies))


-- | 手入力で確定した事実に、証憑を求めるか。取り込んだ明細から特定した事実は、明細が根拠になる。
requiresFactEvidence :: Policy.PolicyState -> Fact.BusinessEvent -> Bool
requiresFactEvidence policies fact = case Fact.factOrigin fact of
    Fact.Manual _ ->
        Fact.factStatus fact == Fact.Confirmed
            && Policy.requiresManualFactEvidence (evidenceRuleOn policies (Fact.factDate fact))
    Fact.Observed _ -> False


-- | 仕訳に直接、証憑を求めるか。判断から作った仕訳には、判断のもとの事実に求める（'requiresFactEvidence'）。
requiresEntryEvidence :: Policy.PolicyState -> Journal.JournalEntry -> Bool
requiresEntryEvidence policies entry = case Journal.origin entry of
    Journal.Manual _ -> Policy.requiresManualJournalEvidence rule
    Journal.OpeningBalance _ -> Policy.requiresOpeningEvidence rule
    _ -> False
    where
        rule = evidenceRuleOn policies (Journal.accountingDate entry)


-- | 仕訳を裏付ける証憑。仕訳の数だけ使うときは、帳簿の状態だけを渡した関数を使い回す（証憑の索引を作り直さない）。
deriveEntryEvidence :: BookState -> Journal.JournalEntry -> Evidence.SubjectEvidenceStatus
deriveEntryEvidence state = \entry ->
    let
        statuses = map statusOf (entryBasis (bookDecisions state) entry)
        attached = Set.toList (Set.fromList [i | Evidence.Evidenced ids <- statuses, i <- toList ids])
        needed =
            requiresEntryEvidence (bookPolicies state) entry
                || any
                    (maybe False (requiresFactEvidence (bookPolicies state)) . (`Fact.findFact` bookFacts state))
                    (entryFacts (bookDecisions state) entry)
        lacking = if needed then Evidence.NoEvidence else Evidence.EvidenceNotApplicable
    in
        if null attached
            then fromMaybe lacking (listToMaybe [status | status@(Evidence.Waived _ _) <- statuses])
            else Evidence.Evidenced attached
    where
        statusOf = Evidence.evidenceStatusOf (bookEvidence state)


-- | 証憑を付ける必要が残っている仕訳か。取り消した仕訳には求めない。使い回し方は 'deriveEntryEvidence' と同じ。
lacksEvidence :: BookState -> Journal.JournalEntry -> Bool
lacksEvidence state = \entry -> isNothing (Journal.reversedBy entry) && evidenceOf entry == Evidence.NoEvidence
    where
        evidenceOf = deriveEntryEvidence state
