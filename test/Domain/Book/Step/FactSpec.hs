-- | 届いた事実の記録（eyrie の設計書 8.4「事実・下書き・証憑の書き換え」）。
module Domain.Book.Step.FactSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Fact
import Domain.Shared.Id (Id, Kind (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Fact.Content qualified as Content
import Domain.Fact.Entity qualified as Entity
import Domain.Fact.Link qualified as Link
import Domain.Master.Counterparty qualified as Counterparty


spec :: Spec
spec = describe "step for facts" $ do
    created <- runIO bookCreated
    let
        supplier = mkId 60
        start =
            unjudged
                (decided empty' [WriteCounterparty (Counterparty.RegisterCounterparty supplier supplierInput)])
                empty'
        empty' = nothingJudged {judgedBook = created}
    base <-
        runIO
            ( expectRight
                "facts"
                (put start (1, [], decided start [recordFact 50, recordFact 51, recordFact 52, draft 53]))
            )
    let
        on = decided
        beside x y = outcomeIn [1] base (on base x) (on base y)
        forged event = put base (2, [1], [FactEvent event])
        recorded fact = forged (FactRecorded fact)
        genuine = Entity.BusinessEvent (mkId 54) (Manual why) Entity.Confirmed (firstRevision :| [])
        firstRevision = Content.Revision 1 (factOf 100) Nothing (Content.Declared (day 2027 2 10))
        deactivated =
            unjudged (on base [WriteCounterparty (Counterparty.DeactivateCounterparty supplier why)]) base

    it "takes separate facts together, and revisions of separate facts" $ do
        beside [recordFact 60] [recordFact 61] `shouldBe` Right Together
        beside [revise 50 200] [revise 51 200] `shouldBe` Right Together
    it "asks when one fact is revised in two ways, or revised and retracted" $ do
        beside [revise 50 200] [revise 50 300] `shouldBe` Right Chosen
        beside [revise 50 200] [retract 50] `shouldBe` Right Chosen
    it "asks when one draft is edited in two ways, or settled beside an edit" $ do
        beside [edit 53 200] [edit 53 300] `shouldBe` Right Chosen
        for_ [WriteFact (ConfirmFact (mkId 53)), WriteFact (DiscardDraftFact (mkId 53))] \settled ->
            beside [edit 53 200] [settled] `shouldBe` Right Chosen
        beside [WriteFact (ConfirmFact (mkId 53))] [WriteFact (DiscardDraftFact (mkId 53))]
            `shouldBe` Right Chosen
    it "takes the same change of a fact once" $
        for_
            [ retract 50
            , WriteFact (ConfirmFact (mkId 53))
            , WriteFact (DiscardDraftFact (mkId 53))
            ]
            \change ->
                beside [change] [change] `shouldBe` Right Together
    it "asks when a fact is rewritten in the same words on two devices" $
        for_ [revise 50 200, edit 53 200] \change -> beside [change] [change] `shouldBe` Right Chosen
    it "keeps every revision, with its reason, after a change that knew the last one" $ do
        first' <- expectRight "a revision" (put base (2, [1], on base [revise 50 200]))
        second <- expectRight "a second revision" (put first' (3, [1, 2], on first' [revise 50 300]))
        fmap
            (fmap Content.revisionContent . Entity.factRevisions)
            (findFact (mkId 50) (bookFacts (judgedBook second)))
            `shouldBe` Just (factOf 300 :| [factOf 200, factOf 100])
        fmap judgedBook (put first' (3, [1], on base [revise 50 300]))
            `shouldBe` Left (OverwritesUnknown (FactCell (mkId 50)))
    it "takes a relation beside a revision or a retraction of the fact it names" $
        for_ [revise 50 200, retract 50, retract 51] \change ->
            beside [link 70 50 51 Settles] [change] `shouldBe` Right Together
    it "asks when two relations close a loop, or say the same thing twice" $ do
        beside [link 70 50 51 Settles] [link 71 51 50 Settles] `shouldBe` Right Chosen
        beside [link 70 50 51 Settles] [link 71 50 51 Settles] `shouldBe` Right Chosen
        beside [link 70 50 51 Settles] [link 71 51 52 Settles] `shouldBe` Right Together
    it "asks when one relation is revoked for two reasons" $ do
        linked <- expectRight "a relation" (put base (2, [1], on base [link 70 50 51 Settles]))
        let
            revoke text = on linked [WriteFact (RevokeFactLink (mkId 70) (reason text))]
        outcomeIn [1, 2] linked (revoke "誤り") (revoke "重複") `shouldBe` Right Chosen
        outcomeIn [1, 2] linked (revoke "誤り") (revoke "誤り") `shouldBe` Right Together
    it "takes a fact with a counterparty that was deactivated beside it" $ do
        let
            withParty = (factOf 100) {counterparty = Just supplier}
            events = on base [record 60 withParty]
        put deactivated (2, [1], events) `shouldSatisfy` taken
        put
            deactivated
            (2, [1], on base [WriteFact (ReviseFact known (mkId 50) CorrectsRecord withParty why)])
            `shouldSatisfy` taken

    describe "a record no device could have written" $ do
        it "is taken only as the first, confirmed or draft, version of a fact" $ do
            recorded genuine `shouldSatisfy` taken
            recorded genuine {Entity.recordedStatus = Entity.Draft} `shouldSatisfy` taken
            recorded genuine {Entity.recordedStatus = Entity.Retracted why (Content.Declared (day 2027 2 10))}
                `shouldSatisfy` refusedOtherwise
            recorded
                genuine {
                    Entity.revisions = Content.Revision 2 (factOf 100) Nothing (Content.Declared (day 2027 2 10)) :| []
                    }
                `shouldSatisfy` refusedOtherwise
            recorded genuine {Entity.revisions = firstRevision :| [firstRevision]}
                `shouldSatisfy` refusedOtherwise
            recorded genuine {Entity.factKey = mkId 50} `shouldSatisfy` notAllowed
        it "rejects future knowledge dates for facts and permits the timezone boundary" $ do
            let
                future = day 2027 2 12
                learned date =
                    genuine {
                        Entity.revisions =
                            Content.Revision 1 (factOf 100) Nothing (Content.Declared date) :| []
                        }
                revised =
                    FactRevised
                        (mkId 50)
                        (Content.Revision 2 (factOf 200) (Just (CorrectsRecord, why)) (Content.Declared future))
                retracted = FactRetracted (mkId 50) why (Content.Declared future)
                recordedAt = UTCTime (day 2027 2 10) 0
            putAt recordedAt base (2, [1], [FactEvent (FactRecorded (learned (day 2027 2 11)))])
                `shouldSatisfy` taken
            for_ [FactRecorded (learned future), revised, retracted] $ \event ->
                putAt recordedAt base (2, [1], [FactEvent event])
                    `shouldBe` Left (DatedAfterRecording future)
        it "is refused for a revision with a wrong number, or without a reason" $ do
            let
                revised n change =
                    forged
                        (FactRevised (mkId 50) (Content.Revision n (factOf 200) change (Content.Declared (day 2027 2 10))))
            revised 2 (Just (CorrectsRecord, why)) `shouldSatisfy` taken
            revised 3 (Just (CorrectsRecord, why)) `shouldSatisfy` refusedOtherwise
            revised 2 Nothing `shouldSatisfy` refusedOtherwise
        it "is refused for a fact, a counterparty or a relation that is not there" $ do
            forged (FactConfirmed (mkId 99)) `shouldSatisfy` notAllowed
            forged (FactConfirmed (mkId 50)) `shouldSatisfy` notAllowed
            forged (DraftFactEdited (mkId 53) (factOf 100) {counterparty = Just (mkId 99)})
                `shouldSatisfy` notAllowed
            forged (FactLinkRevoked (mkId 99) why) `shouldSatisfy` notAllowed
            forged (FactsLinked (Link.FactLink (mkId 70) (mkId 50) (mkId 53) Settles Nothing FactLinkActive))
                `shouldSatisfy` notAllowed
            forged
                ( FactsLinked
                    (Link.FactLink (mkId 70) (mkId 50) (mkId 51) Settles Nothing (FactLinkRevokedStatus why))
                )
                `shouldSatisfy` refusedOtherwise
    where
        known = KnowledgeInput (day 2027 2 10) Nothing
        record n content = WriteFact (RecordFact known (mkId n) AsConfirmed (Manual why) content)
        draft n = WriteFact (RecordFact known (mkId n) AsDraft (Manual why) (factOf 100))
        edit n amount = WriteFact (EditDraftFact (mkId n) (factOf amount))
        revise n amount = WriteFact (ReviseFact known (mkId n) CorrectsRecord (factOf amount) why)
        retract n = WriteFact (RetractFact known (mkId n) why)
        link :: Int -> Int -> Int -> FactRelationKind -> BookCommand
        link n from to relation = WriteFact (LinkFacts (mkId n :: Id 'KLink) (mkId from) (mkId to) relation Nothing)
