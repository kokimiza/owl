-- | 届いた法定保存の記録（eyrie の設計書 8.4「保存要件の評価」）。
module Domain.Book.Step.PreservationSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (addDays, fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Evidence
    ( Acquisition (..)
    , AcquisitionMethod (..)
    , EvidenceCommand (..)
    , EvidenceInput (..)
    )
import Domain.Evidence.Fixture (acquired, evd, input)
import Domain.LegalRule
    ( LegalRule (..)
    , LegalRuleCommand (..)
    , LegalRuleRef (..)
    , mkRuleSetVersion
    , mkRuleVersion
    , ruleSetRules
    )
import Domain.Preservation
import Domain.Preservation.Reassessment (latestAssessment, verificationFreshness)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Storage (Availability (..), FailureReason (..), VerificationResult (..))
import Domain.Taxpayer (PeriodProfile (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Rules (bundledRules)
import Support.Stepping
import Support.TaxpayerFixtures (individualProfile, rangeOf)

import Domain.LegalRule qualified as LegalRule
import Domain.Taxpayer qualified as Taxpayer


spec :: Spec
spec = describe "step for the preservation of evidence" $ do
    created <- runIO bookCreated
    rules <- runIO bundledRules
    profile <- runIO (individualProfile 2027)
    range <-
        runIO
            (maybe (fail "a range") pure (mkDateRange (fromGregorian 2027 1 1) (fromGregorian 2027 12 31)))
    let
        empty' = nothingJudged {judgedBook = created}
        on = decided
        period = profilePeriod profile
        corrected = profile {profileFiling = Taxpayer.WhiteReturn, profileBaseSales = Nothing}
        correct = WriteTaxpayer (Taxpayer.CorrectPeriodProfile corrected why)
        start =
            unjudged
                ( on
                    empty'
                    [ WriteLegalRules (AdoptRuleSet rules)
                    , WriteTaxpayer
                        (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                    , WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)
                    ]
                )
                empty'
        establish n e =
            EstablishObligation
                (mkId n)
                (evd e)
                period
                (ObligationInput OtherDocuments (Just (fromGregorian 2027 3 1)) (Just True) Nothing)
        classified e = ClassifyEvidence (evd e) Nothing
        practice answer =
            DeclarePractice
                period
                ( PracticeDeclaration
                    SalesThresholdExemption
                    (Map.fromList [(c, answer) | r <- ruleSetRules rules, c <- preconditions r])
                )
    base <-
        runIO
            ( expectRight
                "evidence under an obligation"
                ( put
                    start
                    ( 1
                    , []
                    , on
                        start
                        ( [WriteEvidence (AcquireEvidence (evd n) (input c)) | (n, c) <- [(1, 'a'), (2, 'b'), (3, 'c')]]
                            <> map WritePreservation [classified 1, classified 2, establish 10 1]
                        )
                    )
                )
            )
    let
        write = map WritePreservation
        lateTime = UTCTime (fromGregorian 2060 1 1) 43200
        beside x y =
            outcomeAt (UTCTime (fromGregorian 2060 1 1) 43200) [1] base (on base (write x)) (on base (write y))
        forged event = put base (2, [1], [PreservationEvent event])
        afterCorrection = unjudged (on base [correct]) base
        first' = foldr const (error "fixture: no event")
        latest judged = complianceId <$> latestAssessment (evd 1) (bookPreservation (judgedBook judged))

    it "asks when one document is classified in two ways, or for two reasons" $ do
        beside [byUser 1 NonStatutoryReference "控え"] [byUser 1 ScannerPreservation "控え"]
            `shouldBe` Right Chosen
        beside [byUser 1 ScannerPreservation "控え"] [byUser 1 ScannerPreservation "写し"]
            `shouldBe` Right Chosen
        beside [byUser 1 ScannerPreservation "控え"] [byUser 1 ScannerPreservation "控え"]
            `shouldBe` Right Together
        beside [classified 3] [classified 3] `shouldBe` Right Together
        beside [byUser 1 ScannerPreservation "控え"] [byUser 2 ScannerPreservation "控え"]
            `shouldBe` Right Together
    it "asks when a document is put under an obligation and set outside of them" $ do
        beside [establish 11 2] [byUser 2 NonStatutoryReference "控え"] `shouldBe` Right Chosen
        beside [establish 11 2] [byUser 2 ScannerPreservation "控え"] `shouldBe` Right Together
    it "keeps the measures of one document, in either order" $ do
        beside [measure 20 1 TimestampReceived] [measure 21 1 TimestampApplied] `shouldBe` Right Together
        beside [measure 20 1 TimestampReceived] [measure 20 1 TimestampApplied] `shouldBe` Right Chosen
        reached <-
            expectRight
                "two measures"
                (put base (2, [1], on base (write [measure 20 1 TimestampReceived, measure 21 1 TimestampApplied])))
        length (findRecordsOf (evd 1) (bookPreservation (judgedBook reached))) `shouldBe` 2
    it "asks when the practice of one period is declared in two ways" $ do
        beside [practice True] [practice False] `shouldBe` Right Chosen
        beside [practice True] [practice True] `shouldBe` Right Together
        fmap
            judgedBook
            ( put
                (unwrap (put base (2, [1], on base (write [practice True]))))
                (3, [1], on base (write [practice False]))
            )
            `shouldBe` Left (OverwritesUnknown (PracticeCell period))
    it "keeps one history when a third record, knowing one of two equal declarations, repeats it" $ do
        let
            x = on base (write [practice True])
        one <- expectRight "a declaration" (put base (2, [1], x))
        for_ (ordersOf one [[(3, [1], x), (4, [1, 2], x)], [(4, [1, 2], x), (3, [1], x)]]) \reached ->
            fmap (map (length . snd) . allDeclarations . bookPreservation . judgedBook) reached
                `shouldBe` Right [1]
    it "asks when one obligation is released in two ways" $ do
        let
            late = fromGregorian 2060 1 1
            release text = ReleaseObligation (mkId 10) (reason text) late
        beside [release "期限後"] [release "期限切れ"] `shouldBe` Right Chosen
        beside [release "期限後"] [release "期限後"] `shouldBe` Right Together
        beside [release "期限後"] [measure 20 1 TimestampReceived] `shouldBe` Right Together

    describe "a taxpayer's attributes corrected beside the record" $ do
        it
            "FR-RET-005 takes the obligation and the release that were worked out from the earlier attributes"
            $ for_
                [ [establish 11 2]
                , [ReleaseObligation (mkId 10) why (fromGregorian 2060 1 1)]
                , [practice True]
                ]
                \commands -> do
                    let
                        events = on base (write commands)
                    putAt lateTime base (2, [1], events) `shouldSatisfy` taken
                    fmap (bookPreservation . judgedBook) (putAt lateTime afterCorrection (2, [1], events))
                        `shouldBe` fmap (bookPreservation . judgedBook) (putAt lateTime base (2, [1], events))
        it "takes a recalculation from the new attributes, and one from the old after a second correction" $ do
            let
                events = on afterCorrection (write [RecalculateRetention (mkId 10) why])
                again =
                    unjudged
                        ( on
                            afterCorrection
                            [WriteTaxpayer (Taxpayer.CorrectPeriodProfile profile {profileBaseSales = Nothing} why)]
                        )
                        afterCorrection
            put afterCorrection (2, [1], events) `shouldSatisfy` taken
            put again (2, [1], events) `shouldSatisfy` taken
        it "asks when one obligation is recalculated for two reasons, or beside its release" $ do
            let
                next x y =
                    outcomeAt
                        (UTCTime (fromGregorian 2060 1 1) 43200)
                        [1]
                        afterCorrection
                        (on afterCorrection (write x))
                        (on afterCorrection (write y))
                recalculate text = RecalculateRetention (mkId 10) (reason text)
            next [recalculate "訂正"] [recalculate "見直し"] `shouldBe` Right Chosen
            next [recalculate "訂正"] [recalculate "訂正"] `shouldBe` Right Together
            next [recalculate "訂正"] [ReleaseObligation (mkId 10) why (fromGregorian 2060 1 1)]
                `shouldBe` Right Chosen
            next [recalculate "訂正"] [assess 30 0 Nothing] `shouldBe` Right Together
        it "refuses a period of retention that no recorded attributes give" $ do
            let
                events = on base (write [establish 11 2])
            for_ [o | PreservationEvent (ObligationEstablished o) <- events] \o -> do
                let
                    record = latestRetention o
                    altered = record {recordedInput = (recordedInput record) {retentionLossYear = Just True}}
                forged
                    (ObligationEstablished (establishObligation (mkId 11) (evd 2) period (obligationInput o) altered))
                    `shouldSatisfy` refusedOtherwise
                forged (RetentionRecalculated (mkId 10) altered {recordedReason = Just why})
                    `shouldSatisfy` (not . taken)
                forged (RetentionRecalculated (mkId 10) record) `shouldSatisfy` refusedOtherwise
                -- 変わらない再計算は、どの属性からも生じない
                forged (RetentionRecalculated (mkId 10) record {recordedReason = Just why})
                    `shouldSatisfy` notAllowed
            length events `shouldBe` 1

    describe "the assessment of a document" $ do
        it "takes an assessment that knew one of two registrations of the file, in either order" $ do
            let
                registered at =
                    on
                        start
                        [ WriteEvidence
                            ( AcquireEvidence
                                (evd 5)
                                (input 'e') {eiAcquisition = acquired {acquisitionSource = Nothing, acquiredAt = UTCTime at 0}}
                            )
                        ]
                late = fromGregorian 2027 1 12
                -- 属性を記録した課税期間の外なので、評価の前提が変わる
                early = fromGregorian 2026 12 31
            one <- expectRight "a registration" (put start (1, [], registered late))
            let
                assessed = (3, [1], on one (write [classified 5, assessOf 5 30 0 Nothing]))
                again = (2, [], registered early)
            results <- traverse (expectRight "an order") (ordersOf one [[assessed, again], [again, assessed]])
            [a == b | (a, b) <- zip results (drop 1 results)] `shouldBe` [True]
        it "is taken beside every record that changes what it was worked out from" $
            for_
                [ byUser 1 NonStatutoryReference "控え"
                , establish 11 1
                , measure 20 1 TimestampReceived
                , practice True
                , ReleaseObligation (mkId 10) why (fromGregorian 2060 1 1)
                ]
                \change -> beside [assess 30 0 Nothing] [change] `shouldBe` Right Together
        it "is taken beside a correction of the taxpayer's attributes, but not from a writer who knew it" $ do
            autumn <- rangeOf (fromGregorian 2027 10 1) (fromGregorian 2027 12 31)
            let
                correction p' = on base [WriteTaxpayer (Taxpayer.CorrectPeriodProfile p' why)]
                assessed = on base (write [assess 30 0 Nothing])
                -- 訂正の後は、証憑を受け取った日を含む課税期間がない
                moved = correction profile {profileRange = autumn, profileTaxpayerType = LegalRule.Corporation}
                known = unwrap (put base (2, [1], moved))
            for_ [correction corrected, moved] \change ->
                outcomeIn [1] base assessed change `shouldBe` Right Together
            put known (3, [1], assessed) `shouldSatisfy` taken
            put known (3, [1, 2], assessed) `shouldSatisfy` refusedOtherwise
        it "is kept beside another, and both devices name the same latest one" $ do
            beside [assess 30 0 Nothing] [assess 31 60 Nothing] `shouldBe` Right Together
            once <- expectRight "an assessment" (put base (2, [1], on base (write [assess 30 0 Nothing])))
            let
                x = (3, [1, 2], on once (write [assess 31 90 (Just 30)]))
                y = (4, [1, 2], on once (write [assess 32 60 (Just 30)]))
            fmap (fmap latest) (ordersOf once [[x, y], [y, x]])
                `shouldBe` [Right (Just (mkId 31)), Right (Just (mkId 31))]
        it "gives way to the one that replaces it, whatever the clocks said" $ do
            once <- expectRight "an assessment" (put base (2, [1], on base (write [assess 30 600 Nothing])))
            twice <- expectRight "a second one" (put once (3, [1, 2], on once (write [assess 31 0 (Just 30)])))
            latest twice `shouldBe` Just (mkId 31)
        it "must match what its writer knew" $
            for_ (on base (write [assess 30 0 Nothing])) \case
                PreservationEvent (ComplianceAssessed a) -> do
                    forged (ComplianceAssessed a) `shouldSatisfy` taken
                    ( put base (2, [1], [PreservationEvent (ComplianceAssessed a)]) >>= \once -> put once (3, [1, 2], [PreservationEvent (ComplianceAssessed a)])
                        )
                        `shouldSatisfy` notAllowed
                    forged (ComplianceAssessed a {complianceResult = Compliant}) `shouldSatisfy` refusedOtherwise
                    forged (ComplianceAssessed a {complianceFindings = [Satisfied ClassifiedRequirement]})
                        `shouldSatisfy` refusedOtherwise
                other -> expectationFailure (show other)
        it "must be consistent, even when something changed beside it" $ do
            changed <-
                expectRight "a measure" (put base (2, [1], on base (write [measure 20 1 TimestampReceived])))
            for_ (on base (write [assess 30 0 Nothing])) \case
                PreservationEvent (ComplianceAssessed a) -> do
                    let
                        try' altered = put changed (3, [1], [PreservationEvent (ComplianceAssessed altered)])
                        unknown = assured (mkRuleVersion 99)
                        absent = LocationFact (mkId 99) Verified later Nothing
                    try' a `shouldSatisfy` taken
                    try' a {complianceResult = Compliant} `shouldSatisfy` refusedOtherwise
                    try' a {complianceResult = Compliant, complianceFindings = []} `shouldSatisfy` refusedOtherwise
                    try' a {complianceResult = Compliant, complianceFindings = [Satisfied ClassifiedRequirement]}
                        `shouldSatisfy` refusedOtherwise
                    try' a {complianceResult = NotApplicable, complianceFindings = [Satisfied ClassifiedRequirement]}
                        `shouldSatisfy` taken
                    try' a {complianceLocations = [absent]} `shouldSatisfy` refusedOtherwise
                    try' a {complianceRules = [LegalRuleRef i unknown s | LegalRuleRef i _ s <- complianceRules a]}
                        `shouldSatisfy` refusedOtherwise
                    try' a {complianceRuleSet = mkRuleSetVersion "jp-1999.1"} `shouldSatisfy` refusedOtherwise
                    length (complianceRules a) `shouldSatisfy` (> 0)
                    -- 同じ記録でも、変更を知っていたなら計算し直して比べる
                    put changed (3, [1, 2], [PreservationEvent (ComplianceAssessed a)]) `shouldSatisfy` refusedOtherwise
                other -> expectationFailure (show other)
        it "cannot replace the assessment of another document, or one that is not there" $ do
            once <- expectRight "an assessment" (put base (2, [1], on base (write [assessOf 2 30 0 Nothing])))
            for_ (on once (write [assess 31 0 Nothing])) \case
                PreservationEvent (ComplianceAssessed a) ->
                    for_ [30, 31, 99] \n ->
                        put
                            once
                            (3, [1, 2], [PreservationEvent (ComplianceAssessed a {complianceSupersedes = Just (mkId n)})])
                            `shouldSatisfy` notAllowed
                other -> expectationFailure (show other)

    describe "a record of an inspection" $ do
        let
            inspected result =
                on base (write [RecordInspectionExport range (evd 1) result (recordOf 40 1 ExportedForInspection)])
        it "is taken with the measure it adds" $
            for_ [Passed, Failed HashMismatch] \result ->
                put base (2, [1], inspected result) `shouldSatisfy` taken
        it "is refused without the measure, or with that of another document" $ do
            put base (2, [1], [first' (inspected Passed)]) `shouldSatisfy` refusedOtherwise
            put
                base
                ( 2
                , [1]
                ,
                    [ first' (inspected Passed)
                    , PreservationEvent (PreservationRecorded (recordOf 40 2 ExportedForInspection))
                    ]
                )
                `shouldSatisfy` refusedOtherwise
            forged (InspectionExported range (evd 9) (Failed HashMismatch)) `shouldSatisfy` notAllowed

    describe "a record no device could have written" $ do
        it "is refused for a classification that is not derived from how it was received" $ do
            forged (EvidenceClassified (evd 3) (deriveClassification PaperOriginal))
                `shouldSatisfy` refusedOtherwise
            forged (EvidenceClassified (evd 3) (Classification PendingClassification (ClassifiedByUser why)))
                `shouldSatisfy` notAllowed
            forged (EvidenceClassified (evd 9) (Classification ScannerPreservation (ClassifiedByUser why)))
                `shouldSatisfy` notAllowed
        it "rejects a release date after the recording day" $ do
            let
                events =
                    [ event
                    | PreservationEvent event <-
                        on base (write [ReleaseObligation (mkId 10) why (fromGregorian 2060 1 1)])
                    ]
                recordedAt = UTCTime (fromGregorian 2027 4 1) 0
            for_ events $ \event ->
                putAt recordedAt base (2, [1], [PreservationEvent event])
                    `shouldBe` Left (DatedAfterRecording (fromGregorian 2060 1 1))
        it "FR-RET-004 is refused for a release before the period of retention ends" $ do
            let
                released day' = [forged (ObligationReleased (mkId 10) why day' refs) | ObligationReleased _ _ _ refs <- events]
                events =
                    [ e
                    | PreservationEvent e <- on base (write [ReleaseObligation (mkId 10) why (fromGregorian 2060 1 1)])
                    ]
            released (fromGregorian 2060 1 1) `shouldSatisfy` all (not . taken)
            released (addDays 1 (fromGregorian 2027 3 1)) `shouldSatisfy` all notAllowed
            length events `shouldBe` 1
        it "is refused for a measure of a document or an obligation that is not there" $ do
            forged (PreservationRecorded (recordOf 20 9 ExportedForInspection)) `shouldSatisfy` notAllowed
            forged
                (PreservationRecorded (recordOf 20 2 ExportedForInspection) {recordObligation = Just (mkId 10)})
                `shouldSatisfy` notAllowed
    where
        later = UTCTime (fromGregorian 2027 4 1) 0
        byUser e profile text = ClassifyEvidence (evd e) (Just (profile, reason text))
        recordOf :: Int -> Int -> MeasureKind -> PreservationRecord
        recordOf n e kind =
            PreservationRecord (mkId n) (evd e) Nothing kind later (declaredUser "owner") "記録" Nothing
        measure n e kind = RecordPreservation (recordOf n e (TamperPrevention kind))
        assess = assessOf 1
        assessOf :: Int -> Int -> Integer -> Maybe Int -> PreservationCommand
        assessOf e n seconds old =
            AssessCompliance
                (mkId n)
                (evd e)
                (addUTCTime (fromInteger seconds) later)
                verificationFreshness
                ((mkId :: Int -> Id 'KCompliance) <$> old)
