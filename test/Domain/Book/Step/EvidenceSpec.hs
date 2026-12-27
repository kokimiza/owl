-- | 届いた証憑の記録（eyrie の設計書 8.4「事実・下書き・証憑の書き換え」「同じ明細や証憑の取込」）。
module Domain.Book.Step.EvidenceSpec (spec) where

import Data.Foldable (for_)
import Data.List (isPrefixOf)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Evidence
import Domain.Evidence.Fixture hiding (run, supplier)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Evidence.Link qualified as Link
import Domain.Evidence.Record qualified as Record
import Domain.Master.Counterparty qualified as Counterparty


spec :: Spec
spec = describe "step for evidence" $ do
    created <- runIO bookCreated
    let
        supplier = mkId 60
        other = mkId 61
        empty' = nothingJudged {judgedBook = created}
        start =
            unjudged
                ( decided
                    empty'
                    [ WriteCounterparty (Counterparty.RegisterCounterparty supplier supplierInput)
                    , WriteCounterparty (Counterparty.RegisterCounterparty other supplierInput)
                    ]
                )
                empty'
        on = decided
        write = map WriteEvidence
        acquire n c = AcquireEvidence (evd n) (input c)
        about = RefFact (mkId 50)
        unsourced n = AcquireEvidence (evd n) (input 'd') {eiAcquisition = acquired {acquisitionSource = Nothing}}
        amounts n = (fields n) {dfCounterpartyName = Nothing}
    base <-
        runIO
            ( expectRight
                "evidence and a fact"
                (put start (1, [], on start (recordFact 50 : write [acquire 1 'a', acquire 2 'b', acquire 3 'c'])))
            )
    linked <-
        runIO
            ( expectRight
                "a link and a waiver"
                ( put
                    base
                    ( 2
                    , [1]
                    , on
                        base
                        ( write
                            [ LinkEvidence (lnk 1) about (evd 1)
                            , LinkEvidence (lnk 2) about (evd 3)
                            ]
                            <> [recordFact 51]
                            <> write [WaiveEvidence (lnk 3) (RefFact (mkId 51)) NotRequired why]
                        )
                    )
                )
            )
    let
        beside x y = outcomeIn [1, 2] linked (on linked (write x)) (on linked (write y))
        forged event = put linked (3, [1, 2], [EvidenceEvent event])
        fresh = on linked (write [acquire 4 'd'])

    it "takes separate evidence together, and asks when one file is registered twice" $ do
        beside [acquire 4 'd'] [acquire 5 'e'] `shouldBe` Right Together
        beside [acquire 4 'd'] [acquire 5 'd'] `shouldBe` Right Chosen
    it "takes the same registration once, and asks when it differs" $ do
        beside [unsourced 4] [unsourced 4] `shouldBe` Right Together
        -- 取得元は人が書いた文なので、同じ文でも人が選ぶ
        beside [acquire 4 'd'] [acquire 4 'd'] `shouldBe` Right Chosen
        beside [acquire 4 'd'] [AcquireEvidence (evd 4) (input 'd') {eiKind = Receipt}]
            `shouldBe` Right Chosen
    it "keeps the confirmed fields beside an automatic reading" $ do
        let
            reading = on linked (write [RecordDocumentFields (evd 1) (fields 900)])
            confirming' = on linked (write [ConfirmDocumentFields (evd 1) (fields 100)])
            amountOf judged = readField dfAmount <$> findEvidence (evd 1) (bookEvidence (judgedBook judged))
        outcomeIn [1, 2] linked reading confirming' `shouldBe` Right Together
        for_
            ( ordersOf
                linked
                [[(3, [1, 2], reading), (4, [1, 2], confirming')], [(4, [1, 2], confirming'), (3, [1, 2], reading)]]
            )
            \reached ->
                fmap amountOf reached `shouldBe` Right (Just (ConfirmedValue (yen 100)))
    it "FR-EYR-118 takes one file registered on two devices once, and shows the earlier registration" $ do
        let
            registering at who name =
                on
                    linked
                    ( write
                        [ AcquireEvidence
                            (evd 4)
                            (input 'd') {
                                eiAcquisition =
                                    acquired {acquisitionSource = Nothing, acquiredAt = at, acquiredBy = declaredUser who}
                                , eiOriginalName = name
                                }
                        ]
                    )
            earlier = UTCTime (day 2027 1 10) 60
            later = UTCTime (day 2027 1 12) 0
            shown reached =
                [ (acquiredAt a, acquiredBy a, artifactOriginalName (originalArtifact e))
                | Just e <- [findEvidence (evd 4) (bookEvidence (judgedBook reached))]
                , let
                    a = artifactAcquisition (originalArtifact e)
                ]
            records =
                [ (4, [1, 2], registering later "owner" "a.pdf")
                , (5, [1, 2], registering earlier "keeper" "z.pdf")
                , (6, [1, 2], registering earlier "owner" "b.pdf")
                ]
        results <- traverse (expectRight "an order") (ordersOf linked (arrivals records))
        map shown results `shouldBe` replicate 6 [(earlier, declaredUser "keeper", "z.pdf")]
        [a == b | (a, b) <- zip results (drop 1 results)] `shouldBe` replicate 5 True
        map (recordersOf (AcquisitionCell (evd 4))) results `shouldBe` replicate 6 (Set.fromList [4, 5, 6])
    it "asks when the two registrations of one file differ in anything else" $ do
        let
            plain = (input 'd') {eiAcquisition = acquired {acquisitionSource = Nothing}}
            late = plain {eiAcquisition = (eiAcquisition plain) {acquiredAt = UTCTime (day 2027 1 12) 0}}
            register i = [AcquireEvidence (evd 4) i]
        beside (register plain) (register late) `shouldBe` Right Together
        for_
            [ late {eiKind = Receipt}
            , late {eiCounterparty = Just supplier}
            , late {eiMediaType = "image/png"}
            , late {eiSize = 1}
            , late {eiHash = hashOf 'e'}
            , late {eiAcquisition = (eiAcquisition late) {acquisitionMethod = EmailAttachment}}
            , late {eiNote = Just "控え"}
            , late {eiAcquisition = (eiAcquisition late) {acquisitionSource = Just "取引先のサイト"}}
            ]
            \changed -> beside (register plain) (register changed) `shouldBe` Right Chosen
    it "asks when one document is confirmed with two contents, and takes the same amounts once" $ do
        beside [ConfirmDocumentFields (evd 1) (fields 100)] [ConfirmDocumentFields (evd 1) (fields 200)]
            `shouldBe` Right Chosen
        beside [ConfirmDocumentFields (evd 1) (amounts 100)] [ConfirmDocumentFields (evd 1) (amounts 100)]
            `shouldBe` Right Together
        -- 取引先名は人が書いた文なので、同じ文でも人が選ぶ
        beside [ConfirmDocumentFields (evd 1) (fields 100)] [ConfirmDocumentFields (evd 1) (fields 100)]
            `shouldBe` Right Chosen
        beside [ConfirmDocumentFields (evd 1) (fields 100)] [ConfirmDocumentFields (evd 2) (fields 200)]
            `shouldBe` Right Together
    it "asks when one document is read automatically in two ways" $ do
        beside [RecordDocumentFields (evd 1) (fields 100)] [RecordDocumentFields (evd 1) (fields 200)]
            `shouldBe` Right Chosen
        beside [RecordDocumentFields (evd 1) (fields 100)] [RecordDocumentFields (evd 1) (fields 100)]
            `shouldBe` Right Together
    it "keeps one history when a third record, knowing one of two equal confirmations, repeats it" $ do
        let
            x = on linked (write [ConfirmDocumentFields (evd 1) (amounts 100)])
        one <- expectRight "a confirmation" (put linked (3, [1, 2], x))
        for_ (ordersOf one [[(4, [1, 2], x), (5, [1, 2, 3], x)], [(5, [1, 2, 3], x), (4, [1, 2], x)]]) \reached ->
            fmap (fmap fieldConfirmations . findEvidence (evd 1) . bookEvidence . judgedBook) reached
                `shouldBe` Right (Just [amounts 100])
    it "asks when one document is given two counterparties" $ do
        let
            change c = ChangeEvidenceCounterparty (evd 1) (Just c) why
        beside [change supplier] [change other] `shouldBe` Right Chosen
        beside [change supplier] [change supplier] `shouldBe` Right Together
        beside [change supplier] [ConfirmDocumentFields (evd 1) (fields 100)] `shouldBe` Right Together
    it "asks when one document is withdrawn and replaced, or replaced by two" $ do
        beside [WithdrawEvidence (evd 1) why] [SupersedeEvidence (evd 1) (evd 2) why]
            `shouldBe` Right Chosen
        beside [SupersedeEvidence (evd 1) (evd 2) why] [SupersedeEvidence (evd 1) (evd 3) why]
            `shouldBe` Right Chosen
        beside [WithdrawEvidence (evd 1) why] [WithdrawEvidence (evd 1) (reason "誤登録")]
            `shouldBe` Right Chosen
        beside [WithdrawEvidence (evd 1) why] [WithdrawEvidence (evd 1) why] `shouldBe` Right Together
        beside [SupersedeEvidence (evd 1) (evd 2) why] [SupersedeEvidence (evd 1) (evd 2) why]
            `shouldBe` Right Together
    it "asks when the document that replaces another is itself withdrawn or replaced" $ do
        beside [SupersedeEvidence (evd 1) (evd 2) why] [WithdrawEvidence (evd 2) why]
            `shouldBe` Right Chosen
        beside [SupersedeEvidence (evd 1) (evd 2) why] [SupersedeEvidence (evd 2) (evd 1) why]
            `shouldBe` Right Chosen
    it "takes a link beside the withdrawal or replacement of its document, which then supports nothing" $
        for_ [WithdrawEvidence (evd 2) why, SupersedeEvidence (evd 2) (evd 3) why] \gone -> do
            let
                attach = on linked (write [LinkEvidence (lnk 4) (RefFact (mkId 51)) (evd 2)])
                leave = on linked (write [gone])
            outcomeIn [1, 2] linked attach leave `shouldBe` Right Together
            for_ (ordersOf linked [[(3, [1, 2], leave), (4, [1, 2], attach)]]) \reached ->
                fmap (deriveSubjectEvidenceStatus (RefFact (mkId 51)) . bookEvidence . judgedBook) reached
                    `shouldBe` Right (Waived NotRequired why)
    it "takes a waiver beside a link, and uses the evidence" $ do
        let
            -- 仕訳のない事実に、片方は証憑を付け、もう片方は不要と宣言する
            bare = unwrap (put linked (3, [1, 2], on linked [recordFact 52]))
            subject = RefFact (mkId 52)
            attach = on bare (write [LinkEvidence (lnk 5) subject (evd 2)])
            waive = on bare (write [WaiveEvidence (lnk 6) subject NotRequired why])
        outcomeIn [1, 2, 3] bare attach waive `shouldBe` Right Together
        for_
            ( ordersOf
                bare
                [[(4, [1, 2, 3], attach), (5, [1, 2, 3], waive)], [(5, [1, 2, 3], waive), (4, [1, 2, 3], attach)]]
            )
            \reached ->
                fmap (deriveSubjectEvidenceStatus subject . bookEvidence . judgedBook) reached
                    `shouldBe` Right (Evidenced [evd 2])
    it "asks when one link is removed, or one waiver revoked, for two reasons" $ do
        beside [UnlinkEvidence (lnk 1) why] [UnlinkEvidence (lnk 1) (reason "誤り")] `shouldBe` Right Chosen
        beside [UnlinkEvidence (lnk 1) why] [UnlinkEvidence (lnk 1) why] `shouldBe` Right Together
        beside [RevokeWaiver (lnk 3) why] [RevokeWaiver (lnk 3) (reason "誤り")] `shouldBe` Right Chosen
        beside [RevokeWaiver (lnk 3) why] [RevokeWaiver (lnk 3) why] `shouldBe` Right Together
        beside [UnlinkEvidence (lnk 1) why] [UnlinkEvidence (lnk 2) why] `shouldBe` Right Together
    it "asks when one document is linked to one record twice" $
        beside
            [LinkEvidence (lnk 4) (RefFact (mkId 51)) (evd 2)]
            [LinkEvidence (lnk 5) (RefFact (mkId 51)) (evd 2)]
            `shouldBe` Right Chosen
    it "names the range of a change made without knowing another" $ do
        confirmed <-
            expectRight
                "a confirmation"
                (put linked (3, [1, 2], on linked (write [ConfirmDocumentFields (evd 1) (fields 100)])))
        fmap
            judgedBook
            (put confirmed (4, [1, 2], on linked (write [ConfirmDocumentFields (evd 1) (fields 200)])))
            `shouldBe` Left (OverwritesUnknown (ConfirmedFieldsCell (evd 1)))
    it "takes a document whose counterparty was deactivated beside it" $ do
        let
            stopped =
                unjudged (on linked [WriteCounterparty (Counterparty.DeactivateCounterparty supplier why)]) linked
        put
            stopped
            ( 3
            , [1, 2]
            , on linked (write [AcquireEvidence (evd 4) (input 'd') {eiCounterparty = Just supplier}])
            )
            `shouldSatisfy` taken
        put stopped (3, [1, 2], on linked (write [ChangeEvidenceCounterparty (evd 1) (Just supplier) why]))
            `shouldSatisfy` taken

    describe "a record no device could have written" $ do
        it "is refused for a new document that is already confirmed, read or withdrawn" $ do
            put linked (3, [1, 2], fresh) `shouldSatisfy` taken
            [() | "[EvidenceEvent (EvidenceAcquired" `isPrefixOf` show fresh] `shouldBe` [()]
            for_ [e | EvidenceEvent (EvidenceAcquired e) <- fresh] \e -> do
                forged (EvidenceAcquired e {Record.storedConfirmations = [fields 1]})
                    `shouldSatisfy` refusedOtherwise
                forged (EvidenceAcquired e {Record.storedExtracted = Just (fields 1)})
                    `shouldSatisfy` refusedOtherwise
                forged (EvidenceAcquired e {Record.storedEvidenceStatus = Withdrawn why})
                    `shouldSatisfy` refusedOtherwise
                forged (EvidenceAcquired e {Record.storedCounterparty = Just (mkId 99)}) `shouldSatisfy` notAllowed
        it "is refused for a document, a record or a counterparty that is not there" $ do
            forged (DocumentFieldsConfirmed (evd 9) (fields 1)) `shouldSatisfy` notAllowed
            forged (DocumentFieldsConfirmed (evd 1) noDocumentFields) `shouldSatisfy` notAllowed
            forged (EvidenceSuperseded (evd 1) (evd 1) why) `shouldSatisfy` notAllowed
            forged (EvidenceCounterpartyChanged (evd 1) (Just (mkId 99)) why) `shouldSatisfy` notAllowed
            forged (EvidenceUnlinked (lnk 9) why) `shouldSatisfy` notAllowed
            forged (EvidenceWaiverRevoked (lnk 1) why) `shouldSatisfy` notAllowed
            for_ [(evd 9, about), (evd 2, RefFact (mkId 99)), (evd 2, RefEvidence (evd 1))] \(e, subject) ->
                forged (EvidenceLinked (Link.EvidenceLink (lnk 4) subject e Linked Nothing))
                    `shouldSatisfy` notAllowed
        it "is refused for a link or a waiver that is already undone" $ do
            forged (EvidenceLinked (Link.EvidenceLink (lnk 4) about (evd 2) (Unlinked why) Nothing))
                `shouldSatisfy` refusedOtherwise
            forged (EvidenceWaived (Link.EvidenceWaiver (lnk 4) about NotRequired why (Revoked why)))
                `shouldSatisfy` refusedOtherwise
            forged
                ( EvidenceWaived
                    (Link.EvidenceWaiver (lnk 4) about (LegalExceptionApplied exceptionRule) why InEffect)
                )
                `shouldSatisfy` notAllowed
