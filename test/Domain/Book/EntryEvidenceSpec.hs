-- | 仕訳を裏付ける証憑（設計書 6.3、FR-EVD-004、CHK-EVD-03）。
module Domain.Book.EntryEvidenceSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Env (Committed (..))
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.Fact.RecordObservedFact (recordObservedFact)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Port.Decision.RecordDecision
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Evidence.WaiveEvidence
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Fact.RecordObservedFact
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalResponse (..))
import Application.Port.Resolve.Input (JournalRequest (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Book.EntryEvidence
import Domain.Evidence
    ( SubjectEvidenceStatus (..)
    , WaiverKind (..)
    , evidenceId
    , findAllEvidence
    )
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEntry
    , Origin (..)
    , createDraftEntry
    , findEntry
    , origin
    , originDecisions
    )
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures
import Support.Fixtures (expectJust, expectRight, why)
import Support.LedgerFixtures (draft, line)

import Domain.Policy qualified as Policy
import Support.Fixtures qualified as Fixtures


entryOf :: Text -> BookState -> IO JournalEntry
entryOf ref state = do
    i <- expectResolved (resolveEntry (bookLedger state) ref)
    expectJust "entry" (findEntry i (bookLedger state))


-- | 対象に証憑を付けた帳簿。
attachedTo :: Text -> BookState -> IO BookState
attachedTo subject state = do
    e <- expectCommitted (registerEvidence (envOn 7) state (evidenceRequest 'a'))
    l <-
        expectCommitted
            ( linkEvidence
                (envOn 8)
                (committedState e)
                (LinkEvidenceRequest subject (responseEvidence (committedResponse e)) Nothing)
            )
    pure (committedState l)


isEvidenced :: SubjectEvidenceStatus -> Bool
isEvidenced = \case Evidenced [_] -> True; _ -> False


spec :: Spec
spec = describe "deriveEntryEvidence" $ do
    it
        "FR-EVD-004 is backed by evidence attached to the entry, a line, its decision or the fact behind it"
        $ do
            sc <- scenario
            entry <- entryOf (scPurchase sc) (scState sc)
            decision <- expectJust "a decision" (listToMaybe (originDecisions (origin entry)))
            deriveEntryEvidence (scState sc) entry `shouldBe` NoEvidence
            for_
                [ scPurchase sc
                , scPurchase sc <> "/1"
                , displayDecisionIn (bookDecisions (scState sc)) decision
                , scPurchaseFact sc
                ]
                $ \subject -> do
                    state <- attachedTo subject (scState sc)
                    deriveEntryEvidence state entry `shouldSatisfy` isEvidenced
                    -- ほかの仕訳の裏付けにはならない
                    other <- entryOf (scPayment sc) state
                    deriveEntryEvidence state other `shouldBe` NoEvidence
    it
        "FR-EVD-007 tells a declared waiver of the fact from missing evidence, and evidence over a waiver"
        $ do
            sc <- scenario
            entry <- entryOf (scPurchase sc) (scState sc)
            w <-
                expectCommitted
                    ( waiveEvidence
                        (envOn 4)
                        (scState sc)
                        (WaiveEvidenceRequest (scPurchaseFact sc) (Plain Unobtainable) "紛失")
                    )
            deriveEntryEvidence (committedState w) entry `shouldSatisfy` \case Waived Unobtainable _ -> True; _ -> False
            state <- attachedTo (scPurchase sc) (committedState w)
            deriveEntryEvidence state entry `shouldSatisfy` isEvidenced
    it "CHK-EVD-03 asks nothing of an entry whose fact was observed in an imported statement" $ do
        (s, observations) <- imported
        observation <- firstOf observations
        f <-
            expectCommitted
                ( recordObservedFact
                    (envOn 4)
                    s
                    ( RecordObservedFactRequest
                        Nothing
                        (displayObservationIn (bookIngestion s) observation :| [])
                        purchaseContent
                        "明細の支払"
                    )
                )
        d <-
            expectCommitted
                ( recordDecision
                    (envOn 5)
                    (committedState f)
                    ( RecordDecisionRequest
                        (capitalize (responseObservedFact (committedResponse f)))
                        (Just (JournalRequest "機材の購入" True Nothing))
                    )
                )
        ref <- expectJust "an entry" (responseRecordedEntry (committedResponse d))
        entry <- entryOf ref (committedState d)
        entryBasis (bookDecisions (committedState d)) entry
            `shouldSatisfy` any (\case RefFact _ -> True; _ -> False)
        deriveEntryEvidence (committedState d) entry `shouldBe` EvidenceNotApplicable
    it "CHK-EVD-03 asks for the evidence of a manual entry only when the policy in force does" $ do
        s <- bookCreated
        c <- expectCommitted (createDraftJournal (envOn 2) s draftRequest)
        entry <- entryOf (responseDraftEntry (committedResponse c)) (committedState c)
        origin entry `shouldSatisfy` \case Manual _ -> True; _ -> False
        deriveEntryEvidence (committedState c) entry `shouldBe` NoEvidence
        let
            relaxed = Policy.defaultPolicyContent {Policy.evidenceRule = Policy.EvidenceRule False False False}
        events <-
            expectRight
                "policy"
                ( Policy.decide
                    Nothing
                    (Policy.AdoptPolicyVersion Policy.defaultPolicyId relaxed (fromGregorian 2027 1 1) why)
                    Policy.emptyPolicyState
                )
        requiresEntryEvidence (bookPolicies (committedState c)) entry `shouldBe` True
        requiresEntryEvidence (foldl' Policy.applyEvent Policy.emptyPolicyState events) entry
            `shouldBe` False
    it "FR-EVD-004 is not backed by evidence that was withdrawn" $ do
        sc <- scenario
        entry <- entryOf (scPurchase sc) (scState sc)
        attached <- attachedTo (scPurchaseFact sc) (scState sc)
        evidence <- expectJust "evidence" (listToMaybe (findAllEvidence (bookEvidence attached)))
        w <-
            expectCommitted
                ( withdrawEvidence
                    (envOn 9)
                    attached
                    (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence attached) (evidenceId evidence)) "別の取引の資料")
                )
        deriveEntryEvidence (committedState w) entry `shouldBe` NoEvidence
    it
        "CHK-EVD-03 J11 asks for the evidence of an opening balance, but of no entry that takes another back"
        $ do
            let
                entryFrom source kind =
                    expectRight
                        "entry"
                        ( createDraftEntry
                            (Fixtures.mkId 1)
                            (draft (fromGregorian 2027 1 1) "期首" [line Fixtures.bank Debit 1, line Fixtures.payable Credit 1]) {
                                diKind = kind
                                , diOrigin = source
                                }
                        )
            opening <- entryFrom (OpeningBalance why) Opening
            requiresEntryEvidence Policy.emptyPolicyState opening `shouldBe` True
            takingBack <- entryFrom (ScheduledReversalOf (Fixtures.mkId 2)) Regular
            requiresEntryEvidence Policy.emptyPolicyState takingBack `shouldBe` False
