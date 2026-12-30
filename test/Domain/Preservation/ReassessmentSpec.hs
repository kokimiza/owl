{- | 成り立たなくなった保存の評価（設計書 6.20.4、7 章 CHK-PRS-05）。

評価は、その時点の前提での計算の写しで、後から書き換えない。前提が変わって要件を満たさなくなったら、適合のまま
対応済みとして扱わず、直るまで示すことを確かめる。
-}
module Domain.Preservation.ReassessmentSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Word (Word64)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Compliance.ReassessCompliance (reassessCompliance)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.Run (commitCommands)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Compliance.ReassessCompliance
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Resolve.Reference (displayEvidenceIn)
import Domain.Book
import Domain.Book.Step (Judged (..), Refusal (..), nothingJudged)
import Domain.Closing (ClosingError (..))
import Domain.Event
import Domain.LegalRule (LegalRule (..), LegalRuleCommand (..), RuleSet, ruleSetRules)
import Domain.Preservation hiding (NotApplicable)
import Domain.Preservation.Reassessment (latestAssessment, verificationFreshness)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check
import Domain.Shared.Ref (EntityRef (..))
import Domain.Taxpayer (PeriodProfile (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Listing.Preservation (presentPreservationDetail)
import Query.PreservationView
import Query.StatusView (NextAction (..), StatusView (..), statusView)
import Support.AppFixtures
import Support.Fixtures (checkedNow, mkId, reason)
import Support.Rules (bundledRules)
import Support.Stepping (closeMonth, decided, put)
import Support.TaxpayerFixtures (individualProfile, privateProfile)

import Domain.Closing qualified as Closing
import Domain.Closing.Entity qualified as Entity
import Domain.Evidence qualified as Evidence
import Domain.Preservation qualified as Preservation
import Domain.Storage qualified as Storage
import Domain.Taxpayer qualified as Taxpayer


-- | 確かめる帳簿と、適合と評価した電子取引の証憑。
data Assessed = Assessed {
    assessedBook :: BookState
    , assessedEvidence :: Evidence.EvidenceId
    , assessedRules :: RuleSet
    , assessedProfile :: PeriodProfile
    }


ran :: Word64 -> BookState -> NonEmpty BookCommand -> IO BookState
ran n state commands = committedState <$> expectCommitted (commitCommands (envOn n) state commands)


-- | 原本を最後に照合した時刻。
verifiedOn :: UTCTime
verifiedOn = addUTCTime (-3600) (envRecordedAt (envOn 1))


verified :: Word64 -> UTCTime -> Evidence.Evidence -> BookCommand
verified n when' e = verification n when' (Just hash) (Just hash) Storage.Passed
    where
        hash = Evidence.artifactHash (Evidence.originalArtifact e)


verification
    :: Word64
    -> UTCTime
    -> Maybe Evidence.ContentHash
    -> Maybe Evidence.ContentHash
    -> Storage.VerificationResult
    -> BookCommand
verification n when' expected observed result =
    WriteStorage . Storage.RecordVerification $
        Storage.Verification
            (mkId (fromIntegral n))
            (mkId 903)
            Storage.ContentHashVerified
            when'
            (declaredUser "owner")
            "sha256"
            expected
            observed
            result


-- | 評価の直前までの帳簿：規則・納税者・義務・措置・申告・原本の照合がそろっている。
prepared :: IO Assessed
prepared = do
    s <- bookCreated
    rules <- bundledRules
    profile <- individualProfile 2027
    identity <- maybe (fail "storage identity") pure (Storage.mkStorageIdentity "volume:0f3c-55aa")
    received <-
        committedState <$> expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'b'))
    evidence <- firstOf (Evidence.findAllEvidence (bookEvidence received))
    let
        i = Evidence.evidenceId evidence
        period = profilePeriod profile
    ready <-
        ran 3 received $
            WriteLegalRules (AdoptRuleSet rules)
                :| [ WriteTaxpayer
                        (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                   , WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)
                   , WritePreservation (ClassifyEvidence i Nothing)
                   , WritePreservation
                        ( EstablishObligation
                            (mkId 900)
                            i
                            period
                            (ObligationInput OtherDocuments (Just (fromGregorian 2027 3 1)) (Just True) Nothing)
                        )
                   , WriteStorage
                        ( Storage.RegisterStorage
                            (mkId 902)
                            ( Storage.StorageInput
                                Storage.ExternalDisk
                                identity
                                (Set.fromList [Storage.ReadObject, Storage.VerifyObject])
                                []
                            )
                        )
                   , WriteStorage
                        ( Storage.RegisterLocation
                            (mkId 903)
                            ( Storage.LocationInput
                                i
                                (Evidence.artifactId (Evidence.originalArtifact evidence))
                                (mkId 902)
                                (Storage.SealedLocator "sealed:00")
                                "山田"
                                1
                            )
                            verifiedOn
                        )
                   , verified 904 verifiedOn evidence
                   , WritePreservation
                        ( RecordPreservation
                            ( PreservationRecord
                                (mkId 905)
                                i
                                Nothing
                                (TamperPrevention TimestampReceived)
                                verifiedOn
                                (declaredUser "owner")
                                "受領時のタイムスタンプ"
                                Nothing
                            )
                        )
                   , declared rules profile True
                   ]
    pure (Assessed ready i rules profile)


-- | 規則の前提のすべてに、同じ答えをした運用の申告。
declared :: RuleSet -> PeriodProfile -> Bool -> BookCommand
declared rules profile answer =
    WritePreservation . DeclarePractice (profilePeriod profile) $
        PracticeDeclaration
            SalesThresholdExemption
            (Map.fromList [(c, answer) | r <- ruleSetRules rules, c <- preconditions r])


reassessed :: Word64 -> BookState -> IO BookState
reassessed n state =
    committedState
        <$> expectCommitted (reassessCompliance (envOn n) state (ReassessComplianceRequest Nothing))


-- | 適合と評価した帳簿。
compliant :: IO Assessed
compliant = do
    a <- prepared
    state <- reassessed 10 (assessedBook a)
    fmap complianceResult (latestAssessment (assessedEvidence a) (bookPreservation state))
        `shouldBe` Just Compliant
    pure a {assessedBook = state}


-- | 原本の内容が、登録したときと違っていた。
damagedOriginal :: BookState -> IO BookCommand
damagedOriginal state = do
    evidence <- firstOf (Evidence.findAllEvidence (bookEvidence state))
    other <- either (fail . show) pure (Evidence.mkContentHash (T.replicate 64 "c"))
    pure $
        verification
            908
            (addUTCTime 60 verifiedOn)
            (Just (Evidence.artifactHash (Evidence.originalArtifact evidence)))
            (Just other)
            (Storage.Failed Storage.HashMismatch)


damage :: Word64 -> BookState -> IO BookState
damage n state = do
    found <- damagedOriginal state
    ran n state (found :| [])


checkAt :: Maybe UTCTime -> BookState -> [(CheckStatus, [EntityRef])]
checkAt when' state =
    [ (checkStatus c, [ref | Finding refs <- checkFindings c, ref <- refs])
    | c <- checkBook emptyCheckInputs {checkedAt = when'} state
    , checkId c == "CHK-PRS-05"
    ]


listed :: BookState -> [(CheckStatus, [EntityRef])]
listed = checkAt (Just checkedNow)


settled :: Assessed -> BookState -> [Bool]
settled a state = [isSettled r | r <- preservationRows checkedNow state, rowEvidence r == assessedEvidence a]


nothingToAssess :: BookState -> Bool
nothingToAssess state = case reassessCompliance (envOn 90) state (ReassessComplianceRequest Nothing) of
    Left NothingToRecord -> True
    _ -> False


warned :: Assessed -> [(CheckStatus, [EntityRef])]
warned a = [(Warning, [RefEvidence (assessedEvidence a)])]


spec :: Spec
spec = describe "assessments that no longer hold" do
    it "FR-PRS-005 leaves an assessment that still holds settled, with nothing to assess again" do
        a <- compliant
        listed (assessedBook a) `shouldBe` [(Passed, [])]
        settled a (assessedBook a) `shouldBe` [True]
        assessedBook a `shouldSatisfy` nothingToAssess
    it
        "FR-PRS-005 no longer counts it as settled once the original is found damaged, and keeps the former assessment"
        do
            a <- compliant
            damaged <- damage 11 (assessedBook a)
            listed damaged `shouldBe` warned a
            settled a damaged `shouldBe` [False]
            damaged `shouldSatisfy` (not . nothingToAssess)
            map complianceResult (findAssessmentsOf (assessedEvidence a) (bookPreservation damaged))
                `shouldBe` [Compliant]
    it "17.3 counts it among the evidence to review in the state of the book" do
        a <- compliant
        damaged <- damage 11 (assessedBook a)
        let
            open state = statusPreservationOpen (statusView Nothing (fromGregorian 2027 3 1) checkedNow state)
        map open [assessedBook a, damaged] `shouldBe` [0, 1]
        statusNext (statusView Nothing (fromGregorian 2027 3 1) checkedNow damaged)
            `shouldContain` [ReviewPreservation]
    it "FR-PRS-005 keeps showing it after it is assessed again, until the original is sound" do
        a <- compliant
        damaged <- damage 11 (assessedBook a)
        again <- reassessed 12 damaged
        listed again `shouldBe` warned a
        evidence <- firstOf (Evidence.findAllEvidence (bookEvidence again))
        sound <- ran 13 again (verified 906 (addUTCTime 120 verifiedOn) evidence :| [])
        listed sound `shouldBe` [(Passed, [])]
        settled a sound `shouldBe` [False]
        done <- reassessed 14 sound
        settled a done `shouldBe` [True]
    it "FR-PRS-005 shows it when the practice declared for the period no longer meets the conditions" do
        a <- compliant
        changed <- ran 11 (assessedBook a) (declared (assessedRules a) (assessedProfile a) False :| [])
        listed changed `shouldBe` warned a
    it "FR-TXP-006 AC-123 judges nothing more once the period turns out not to be one of a business" do
        a <- compliant
        private <- privateProfile 2027
        corrected <-
            ran 11 (assessedBook a) $
                WriteTaxpayer (Taxpayer.CorrectPeriodProfile private (reason "事業をしていなかった")) :| []
        listed corrected `shouldBe` warned a
        judged <- reassessed 12 corrected
        map complianceResult (findAssessmentsOf (assessedEvidence a) (bookPreservation judged))
            `shouldBe` [Preservation.NotJudged, Compliant]
        -- 判定しないと記録したものは、評価し直しても変わらないので、対応の残りに数えない
        judged `shouldSatisfy` nothingToAssess
        listed judged `shouldBe` [(Passed, [])]
        statusPreservationOpen (statusView Nothing (fromGregorian 2027 3 1) checkedNow judged) `shouldBe` 0
    it "FR-STG-003 holds for as long as a verification counts as recent, and not a second longer" do
        a <- compliant
        let
            limit = addUTCTime verificationFreshness verifiedOn
        checkAt (Just limit) (assessedBook a) `shouldBe` [(Passed, [])]
        checkAt (Just (addUTCTime 1 limit)) (assessedBook a) `shouldBe` warned a
    it
        "DEC-014 reports the check as not run without a time, and as not applicable without any assessment"
        do
            a <- compliant
            checkAt Nothing (assessedBook a) `shouldBe` [(NotChecked, [])]
            before' <- prepared
            listed (assessedBook before') `shouldBe` [(NotApplicable, [])]
    it "FR-PRS-005 does not call lapsed what never met the requirements" do
        a <- prepared
        damaged <- damage 9 (assessedBook a)
        state <- reassessed 10 damaged
        listed state `shouldBe` [(Passed, [])]
        settled a state `shouldBe` [False]
    it
        "FR-PRS-001 shows evidence that was out of scope and is now classified as an electronic transaction"
        do
            book <- bookCreated
            received <-
                committedState <$> expectCommitted (registerEvidence (envOn 2) book (evidenceRequest 'b'))
            evidence <- Evidence.evidenceId <$> firstOf (Evidence.findAllEvidence (bookEvidence received))
            let
                classified profile = WritePreservation (ClassifyEvidence evidence (Just (profile, reason "分類の見直し")))
            state <-
                ran
                    8
                    received
                    ( classified NonStatutoryReference
                        :| [ WritePreservation
                                (AssessCompliance (mkId 907) evidence verifiedOn verificationFreshness Nothing)
                           ]
                    )
            listed state `shouldBe` [(Passed, [])]
            back <- ran 9 state (classified ElectronicTransactionPreservation :| [])
            listed back `shouldBe` [(Warning, [RefEvidence evidence])]
            [isSettled r | r <- preservationRows checkedNow back, rowEvidence r == evidence] `shouldBe` [False]
    it "FR-RET-005 leaves out evidence whose obligation was released after its period" do
        a <- compliant
        damaged <- damage 9 (assessedBook a)
        released <-
            ran
                11
                damaged
                (WritePreservation (ReleaseObligation (mkId 900) (reason "保存期間の経過") (fromGregorian 2060 1 1)) :| [])
        listed damaged `shouldBe` warned a
        checkAt (Just (UTCTime (fromGregorian 2060 1 1) 0)) released `shouldBe` [(Passed, [])]
    it "FR-RET-004 shows evidence that was called non-statutory while its obligation still runs" do
        a <- compliant
        reference <-
            ran
                11
                (assessedBook a)
                ( WritePreservation
                    (ClassifyEvidence (assessedEvidence a) (Just (NonStatutoryReference, reason "控え")))
                    :| []
                )
        listed reference `shouldBe` warned a
        settled a reference `shouldBe` [False]
    it
        "FR-RET-004 shows evidence again when a correction extends the retention of a released obligation"
        do
            a <- compliant
            let
                exempt = (assessedProfile a) {profileConsumptionTax = Taxpayer.ExemptBusiness}
                afterExempt = fromGregorian 2034 1 1
                checkOn = checkAt (Just (UTCTime afterExempt 0))
            shortened <-
                ran 11 (assessedBook a) (WriteTaxpayer (Taxpayer.CorrectPeriodProfile exempt (reason "免税")) :| [])
            released <-
                ran
                    12
                    shortened
                    (WritePreservation (ReleaseObligation (mkId 900) (reason "保存期間の経過") afterExempt) :| [])
            checkOn released `shouldBe` [(Passed, [])]
            extended <-
                ran
                    13
                    released
                    (WriteTaxpayer (Taxpayer.CorrectPeriodProfile (assessedProfile a) (reason "課税")) :| [])
            checkOn extended `shouldBe` warned a
    it "FR-EVD-008 leaves out withdrawn evidence" do
        a <- compliant
        damaged <- damage 11 (assessedBook a)
        withdrawn <-
            expectCommitted
                ( withdrawEvidence
                    (envOn 12)
                    damaged
                    (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence damaged) (assessedEvidence a)) "誤登録")
                )
        listed (committedState withdrawn) `shouldBe` [(Passed, [])]
    it "FR-CLS-003 asks a close to acknowledge it" do
        a <- compliant
        damaged <- damage 11 (assessedBook a)
        let
            asked :: BookState -> [Text]
            asked state = case closePeriod (envOn 91) state (ClosePeriodRequest "2027-01" [] emptyCheckInputs) of
                Left (Rejected [BookClosingError (Unacknowledged checks)]) -> filter (== "CHK-PRS-05") (map checkId checks)
                _ -> ["not asked"]
        map asked [assessedBook a, damaged] `shouldBe` [[], ["CHK-PRS-05"]]
    it
        "FR-CLS-003 takes a received close beside what makes an assessment lapse, but not one that leaves out the check"
        do
            a <- compliant
            verificationCommand <- damagedOriginal (assessedBook a)
            let
                seenBy = nothingJudged {judgedBook = assessedBook a} :: Judged Int
                received =
                    decided
                        seenBy
                        [closeMonth emptyCheckInputs {checkedAt = Just checkedNow} 80 "2027-01" (assessedBook a)]
                bodies = [c | ClosingEvent (Closing.PeriodClosed c) <- received]
                without key =
                    [ case event of
                        ClosingEvent (Closing.PeriodClosed c) ->
                            ClosingEvent
                                ( Closing.PeriodClosed
                                    c {Entity.completedChecks = filter ((/= key) . checkId) (Entity.completedChecks c)}
                                )
                        _ -> event
                    | event <- received
                    ]
                isMissed key = \case Left (MissedByClosing found) -> key `elem` map checkId found; _ -> False
            [checkStatus c | body <- bodies, c <- Closing.closeChecks body, checkId c == "CHK-PRS-05"]
                `shouldBe` [Passed]
            beside <- either (fail . show) pure (put seenBy (2, [], decided seenBy [verificationCommand]))
            put beside (1, [2], received) `shouldSatisfy` isMissed "CHK-PRS-05"
            for_ [seenBy, beside] \state ->
                put state (1, [], received) `shouldSatisfy` either (const False) (const True)
            [key | key <- ["CHK-PRS-05", "CHK-INT-04"], not (isMissed key (put seenBy (1, [], without key)))]
                `shouldBe` []
    it "FR-PRS-006 explains both the recorded result and the result under the current conditions" do
        a <- compliant
        damaged <- damage 11 (assessedBook a)
        row <- firstOf (preservationRows checkedNow damaged)
        let
            shown = presentPreservationDetail Japanese damaged row
        filter (T.isInfixOf "（今は成り立たない）") shown `shouldSatisfy` ((== 1) . length)
        filter (T.isInfixOf "今の前提で計算し直した結果") shown `shouldSatisfy` ((== 1) . length)
