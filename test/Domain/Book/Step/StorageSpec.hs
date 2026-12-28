-- | 届いた保存先・所在と、原本の抹消の記録（eyrie の設計書 8.4「抹消と、保存義務などの並行」）。
module Domain.Book.Step.StorageSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book
import Domain.Book.Context (findUsableLocations)
import Domain.Book.Step
import Domain.Event
import Domain.Evidence
    ( EvidenceCommand (..)
    , artifactHash
    , artifactId
    , findEvidence
    , originalArtifact
    )
import Domain.Evidence.Fixture (evd, input)
import Domain.LegalRule (LegalRuleCommand (..))
import Domain.Preservation
    ( PreservationCommand (..)
    , PreservationProfile (..)
    )
import Domain.Preservation.Reassessment (verificationFreshness)
import Domain.Redaction
    ( RedactedValue (..)
    , RedactionBasis (..)
    , RedactionCommand (..)
    , RedactionError (..)
    , RedactionEvent (..)
    , isRedacted
    , isValueRedacted
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Reason (Reason, mkReason)
import Domain.Storage
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Rules (bundledRules)
import Support.Stepping
import Support.TaxpayerFixtures (individualProfile)

import Domain.Taxpayer qualified as Taxpayer


spec :: Spec
spec = describe "step for storage and the redaction of originals" $ do
    created <- runIO bookCreated
    rules <- runIO bundledRules
    profile <- runIO (individualProfile 2027)
    identity' <- runIO (expectJust "an identity" (mkStorageIdentity "volume:0f3c-55aa"))
    other' <- runIO (expectJust "another identity" (mkStorageIdentity "volume:ffff-0000"))
    let
        empty' = nothingJudged {judgedBook = created}
        keep n = evd n
        classify n profile' why' = WritePreservation (ClassifyEvidence (keep n) (Just (profile', why')))
        start =
            unwrap
                ( put
                    empty'
                    ( 1
                    , []
                    , decided
                        empty'
                        ( [ WriteLegalRules (AdoptRuleSet rules)
                          , WriteTaxpayer
                                (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                          , WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)
                          ]
                            <> [WriteEvidence (AcquireEvidence (keep n) (input c)) | (n, c) <- [(1, 'a'), (2, 'b')]]
                            <> [classify 1 NonStatutoryReference why, WriteStorage (RegisterStorage disk (provider identity'))]
                        )
                    )
                )
        disk = mkId 10
        provider i = StorageInput ExternalDisk i (Set.fromList [ReadObject, VerifyObject, GetMetadata]) []
        original n = originalArtifact <$> findEvidence (keep n) (bookEvidence (judgedBook start))
        artifactOfKept = maybe (error "fixture: no artifact") artifactId (original 1)
        hashOfKept = artifactHash <$> original 1
        locate n name =
            WriteStorage
                ( RegisterLocation
                    (mkId n)
                    (LocationInput (keep 1) artifactOfKept disk (SealedLocator name) "山田" 1)
                    (at 1)
                )
        remove n because = WriteStorage (RemoveLocation (mkId n) because today)
        redact because = Redact (RedactOriginal (keep 1) because today)
        observe n availability d = WriteStorage (RecordAvailability (mkId n) availability (at d))
        verify n location result d =
            WriteStorage
                ( RecordVerification
                    Verification {
                        verificationId = mkId n
                        , verifiedLocation = mkId location
                        , verificationKind = ContentHashVerified
                        , verifiedAt = at d
                        , verifiedBy = declaredUser "owner"
                        , verificationMethod = "sha256"
                        , expectedHash = hashOfKept
                        , observedHash =
                            hashOfKept
                        , verificationResult = result
                        }
                )
        base = put start (2, [1], decided start [locate 20 "a"])
        beside x y = base >>= \b -> outcomeIn [1, 2] b (decided b x) (decided b y)
        both x y = do
            b <- base
            one <- put b (101, [1, 2], decided b x)
            put one (102, [1, 2], decided b y)
        after' x known y = do
            b <- base
            one <- put b (3, [1, 2], decided b x)
            put one (4, known, decided b y)
        locationIn n = findLocation (mkId n) . bookStorage . judgedBook
        other = reasonFor "保管の見直し"

    describe "所在" $ do
        it "ST4 並行した観測と検証は統合し、時刻の新しいものが今の状態になる" $ do
            beside [observe 20 Offline 3] [verify 30 20 Passed 2] `shouldBe` Right Together
            beside [observe 20 Offline 2] [observe 20 Online 2] `shouldBe` Right Together
            fmap
                (fmap observedAvailability . (currentObservation =<<) . locationIn 20)
                (both [observe 20 Offline 3] [verify 30 20 Passed 2])
                `shouldBe` Right (Just Offline)

        it "別々の所在の登録と、別々の保存先の登録は統合する" $ do
            beside [locate 21 "b"] [locate 22 "c"] `shouldBe` Right Together
            beside [locate 21 "b"] [WriteStorage (RegisterStorage (mkId 11) (provider other'))]
                `shouldBe` Right Together

        it "ST6 識別子も内容も同じ保存先の登録は、一つにまとめる" $ do
            let
                register n i = [WriteStorage (RegisterStorage (mkId n) (provider i))]
            beside (register 11 other') (register 11 other') `shouldBe` Right Together
            fmap
                (length . findAllStorage . bookStorage . judgedBook)
                (both (register 11 other') (register 11 other'))
                `shouldBe` Right 2

        it "ST6 同じ保存先の、識別子の違う登録は、人が選ぶ" $
            beside
                [WriteStorage (RegisterStorage (mkId 11) (provider other'))]
                [WriteStorage (RegisterStorage (mkId 12) (provider other'))]
                `shouldBe` Right Chosen

        it "同じ所在を並行して外したら、両方の理由を残して統合する" $ do
            beside [remove 20 why] [remove 20 why] `shouldBe` Right Together
            beside [remove 20 why] [remove 20 other] `shouldBe` Right Together
            fmap (fmap locationStatus . locationIn 20) (both [remove 20 why] [remove 20 other])
                `shouldSatisfy` \case
                    Right (Just (Removed reasons)) -> Set.fromList (foldr (:) [] reasons) == Set.fromList [why, other]
                    _ -> False

        it "外した所在への、知らずに記録した観測と検証は残す" $ do
            beside [remove 20 why] [verify 30 20 Passed 2] `shouldBe` Right Together
            beside [remove 20 why] [observe 20 Offline 2] `shouldBe` Right Together

        it "外したことを知っていた人の記録は断る" $
            for_ [observe 20 Offline 2, verify 30 20 Passed 2, remove 20 other] \later ->
                after' [remove 20 why] [1, 2, 3] [later] `shouldSatisfy` notAllowed

        it "ST3 所在を外したことと、並行した保存義務は、人が選ぶ" $
            beside [remove 20 why] [classify 1 ScannerPreservation why] `shouldBe` Right Chosen

    describe "原本の抹消" $ do
        it "抹消と並行した保存の対象への変更は、人が選ぶ" $
            beside [redact why] [classify 1 ScannerPreservation why] `shouldBe` Right Chosen

        it "抹消の可否を変えない記録とは統合する" $
            for_
                [ verify 30 20 Passed 2
                , observe 20 Offline 2
                , classify 2 ScannerPreservation why
                , remove 20 other
                , locate 21 "b"
                ]
                \x -> beside [redact why] [x] `shouldBe` Right Together

        it "9.15.4 知らずに登録した所在は帳簿に残し、開ける所在には数えない" $ do
            let
                reached = both [redact why] [locate 21 "b"]
            fmap (map locationId . findLocationsOf (keep 1) . bookStorage . judgedBook) reached
                `shouldBe` Right [mkId 20, mkId 21]
            fmap (findUsableLocations (keep 1) . judgedBook) reached `shouldBe` Right []

        it "同じ原本の二つの抹消は統合する" $ do
            beside [redact why] [redact why] `shouldBe` Right Together
            beside [redact why] [redact other] `shouldBe` Right Together
            fmap (isRedacted artifactOfKept . bookRedactions . judgedBook) (both [redact why] [redact other])
                `shouldBe` Right True

        it "外した所在を知っていた人の抹消は、残りの所在だけを外す" $ do
            let
                reached = do
                    b <- base
                    one <- put b (3, [1, 2], decided b [locate 21 "b", remove 20 other])
                    put one (4, [1, 2, 3], decided one [redact why])
            fmap (fmap locationStatus . locationIn 20) reached `shouldBe` Right (Just (Removed (pure other)))
            fmap (fmap locationStatus . locationIn 21) reached `shouldBe` Right (Just (Removed (pure why)))

        it "抹消を知っていた人の、抹消と所在の登録は断る" $
            for_ [redact other, locate 21 "b"] \later ->
                after' [redact why] [1, 2, 3] [later] `shouldSatisfy` notAllowed

        it "知っていた所在を書き落とした抹消と、所在を外す記録のない抹消は断る" $ do
            let
                forged events = base >>= \b -> put b (3, [1, 2], events)
            forged [RedactionEvent (OriginalRedacted (keep 1) artifactOfKept why today [])]
                `shouldSatisfy` refusedOtherwise
            forged [RedactionEvent (OriginalRedacted (keep 1) artifactOfKept why today [mkId 20])]
                `shouldSatisfy` refusedOtherwise

        it "保存義務の続く原本の抹消は断る" $
            put
                start
                ( 2
                , [1]
                ,
                    [ RedactionEvent
                        (OriginalRedacted (keep 2) (maybe artifactOfKept artifactId (original 2)) why today [])
                    ]
                )
                `shouldSatisfy` notAllowed
    describe "保存の評価" $ do
        let
            assess = WritePreservation (AssessCompliance (mkId 40) (keep 1) (at 9) verificationFreshness Nothing)
            changes = [observe 20 Offline 3, verify 30 20 Passed 2, locate 21 "b", remove 20 why, redact why]
        it "並行した所在と抹消の記録があっても受け取る" $
            for_ changes \change -> beside [assess] [change] `shouldBe` Right Together
        it "所在をまだ知らない抹消と並行した評価も受け取る" $ do
            let
                reached = do
                    located <- put start (2, [1], decided start [locate 21 "b"])
                    redacted <- put located (3, [1], decided start [redact why])
                    put redacted (4, [1, 2], decided located [assess])
            reached `shouldSatisfy` taken
        it "その記録を知っていたのに、数えずに出した評価は断る" $
            for_ changes \change ->
                after' [change] [1, 2, 3] [assess] `shouldSatisfy` refusedOtherwise
    describe "値の抹消の宣言" $ do
        let
            recorded = unwrap (put empty' (1, [], []) >>= \j -> put j (2, [1], []))
            note tx slot =
                RedactedValue tx slot 0 "memo" (day 2027 2 10) NotBookEntry
            declare values = [RedactionEvent (ValuesRedacted values why today)]
            erased judged tx slot =
                isValueRedacted tx slot (bookRedactions (judgedBook judged))
        it "FR-VER-001 accepts erasing a side note on a record in the book" $ do
            done <- expectRight "declaring" (put recorded (3, [1, 2], declare (note (mkId 1) 0 :| [])))
            erased done (mkId 1) 0 `shouldBe` True
        it "FR-VER-001 refuses erasing a value on a record that is not in the book" $
            put recorded (3, [1, 2], declare (note (mkId 99) 0 :| []))
                `shouldBe` Left (NotAllowed [BookRedactionError (ValueTargetUnknown (mkId 99))])
        it "FR-VER-001 refuses a field that cannot be erased" $
            put
                recorded
                (3, [1, 2], declare ((note (mkId 1) 0) {redactedField = "amount"} :| []))
                `shouldBe` Left (NotAllowed [BookRedactionError (NotRedactable "amount")])
        it "FR-VER-001 merges the same value erased in parallel" $ do
            done <-
                expectRight
                    "both"
                    ( put recorded (3, [1], declare (note (mkId 1) 0 :| []))
                        >>= \j -> put j (4, [1], declare (note (mkId 1) 0 :| []))
                    )
            erased done (mkId 1) 0 `shouldBe` True
        it "FR-VER-001 refuses erasing again a value the writer had seen erased" $ do
            done <- expectRight "first" (put recorded (3, [1, 2], declare (note (mkId 1) 0 :| [])))
            put done (4, [1, 2, 3], declare (note (mkId 1) 0 :| []))
                `shouldBe` Left (NotAllowed [BookRedactionError (ValueAlreadyRedacted (mkId 1) 0)])
    where
        today :: Day
        today = day 2027 6 1
        at n = UTCTime (day 2027 5 n) 0
        reasonFor :: Text -> Reason
        reasonFor = either (error . show) id . mkReason
