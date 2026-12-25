-- | 記録との関連付け・取消・免除（設計書 6.3、E4）のテスト。
module Domain.Evidence.LinkSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Evidence
import Domain.Evidence.Fixture
import Domain.LegalRule.Ref (LegalRuleRef (..), ReviewStatus (..))
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref
import Support.Fixtures

import Domain.Shared.Check qualified as Check


spec :: Spec
spec = do
    describe "LinkEvidence（FR-EVD-004：多対多）" $ do
        it "links one evidence to several subjects" $ do
            let
                st =
                    stateFrom
                        (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), LinkEvidence (lnk 2) (fact 2) (evd 1)])
            (map linkId (findLinksOf (fact 1) st), map linkId (findLinksOf (fact 2) st))
                `shouldBe` ([lnk 1], [lnk 2])
        it "links several evidences to one subject" $
            map
                linkedEvidence
                ( findLinksOf
                    (fact 1)
                    ( stateFrom
                        (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), LinkEvidence (lnk 2) (fact 1) (evd 2)])
                    )
                )
                `shouldBe` [evd 1, evd 2]
        it "rejects an unknown subject" $
            run registered (LinkEvidence (lnk 1) (fact 99) (evd 1)) `shouldRejectWith` SubjectNotFound (fact 99)
        it "rejects evidence as the subject of evidence" $
            run registered (LinkEvidence (lnk 1) (RefEvidence (evd 2)) (evd 1))
                `shouldRejectWith` InvalidSubject (RefEvidence (evd 2))
        it "rejects an unknown evidence" $
            run registered (LinkEvidence (lnk 1) (fact 1) (evd 9)) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects linking a withdrawn evidence" $
            run (registered <> [WithdrawEvidence (evd 1) why]) (LinkEvidence (lnk 1) (fact 1) (evd 1))
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects linking a superseded evidence (link the new one instead)" $
            run (registered <> [SupersedeEvidence (evd 1) (evd 2) why]) (LinkEvidence (lnk 1) (fact 1) (evd 1))
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects the same subject and evidence linked twice" $
            run (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]) (LinkEvidence (lnk 2) (fact 1) (evd 1))
                `shouldRejectWith` AlreadyLinked (lnk 1)
        it "rejects a duplicate link id" $
            run (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]) (LinkEvidence (lnk 1) (fact 2) (evd 2))
                `shouldRejectWith` DuplicateLinkId (lnk 1)

    describe "FR-EVD-004 FR-JNL-012 仕訳明細への関連付け" $ do
        it "can link to a stable journal line identifier" $ do
            let
                target = RefLine (LineId (mkId 25) 2)
            decide
                ctx {subjectExists = (== target)}
                (LinkEvidence (lnk 1) target (evd 1))
                (stateFrom registered)
                `shouldSatisfy` (\case Right [EvidenceLinked link] -> linkSubject link == target; _ -> False)
        it "rejects clearing as a direct evidence target even if it exists" $ do
            let
                target = RefClearing (mkId 25)
            decide ctx {subjectExists = const True} (LinkEvidence (lnk 1) target (evd 1)) (stateFrom registered)
                `shouldBe` Left [InvalidSubject target]
        it "FR-TRC-005 retains a link's note independently of the revocation reason" $ do
            let
                st =
                    stateFrom
                        (registered <> [LinkEvidenceWithNote (lnk 1) (fact 1) (evd 1) "明細を確認", UnlinkEvidence (lnk 1) why])
            fmap (\link -> (linkNote link, linkStatus link)) (findLink (lnk 1) st)
                `shouldBe` Just (Just "明細を確認", Unlinked why)

    describe "E4 FR-EVD-003 FR-EVD-007 FR-EVD-008 AC-053" $ do
        it "distinguishes an out-of-scope record from a required record with missing evidence" $ do
            deriveEvidenceRequirementStatus False (fact 1) emptyEvidenceState `shouldBe` EvidenceNotApplicable
            deriveEvidenceRequirementStatus True (fact 1) emptyEvidenceState `shouldBe` NoEvidence
        it "reports altered and missing files against the affected evidence ids" $
            checkEvidence
                (Map.fromList [(evd 1, Altered (hashOf 'c')), (evd 2, Missing)])
                []
                (stateFrom registered)
                `shouldBe` [ Check.mkCheckResult "CHK-EVD-01" Check.Error [Check.Finding [RefEvidence (evd 1)]]
                           , Check.mkCheckResult "CHK-EVD-02" Check.Warning [Check.Finding [RefEvidence (evd 2)]]
                           , Check.notApplicable "CHK-EVD-03"
                           , Check.notApplicable "CHK-EVD-04"
                           ]
        it "does not treat a link or missing filesystem input as proof of integrity" $ do
            let
                st = stateFrom (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
            filter
                ((== "CHK-EVD-04") . Check.checkId)
                (checkEvidence (Map.singleton (evd 1) NotHashed) [fact 1] st)
                `shouldBe` [ Check.mkCheckResult
                                "CHK-EVD-04"
                                Check.NotChecked
                                [Check.Finding [RefEvidence (evd 1)], Check.Finding [RefEvidence (evd 2)]]
                           ]
        it "reports only required records lacking both valid evidence and a waiver" $ do
            let
                st =
                    stateFrom
                        ( registered
                            <> [LinkEvidence (lnk 1) (fact 1) (evd 1), WaiveEvidence (lnk 2) (fact 2) NotRequired why]
                        )
            let
                files = Map.fromList [(evd 1, Intact), (evd 2, Intact)]
            filter ((== "CHK-EVD-03") . Check.checkId) (checkEvidence files [fact 1, fact 2, fact 3] st)
                `shouldBe` [Check.mkCheckResult "CHK-EVD-03" Check.Warning [Check.Finding [fact 3]]]
        it "reports every violation at once" $
            run registered (LinkEvidence (lnk 1) (fact 99) (evd 9))
                `shouldBe` Left [SubjectNotFound (fact 99), EvidenceNotFound (evd 9)]

    describe "UnlinkEvidence（FR-TRC-005：取消も履歴に残す）" $ do
        let
            s = registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), UnlinkEvidence (lnk 1) (reason "誤った関連付け")]
        it "an unlinked link is no longer active on the subject" $
            findLinksOf (fact 1) (stateFrom s) `shouldBe` []
        it "the link stays as history with its reason" $
            linkStatus <$> findLink (lnk 1) (stateFrom s) `shouldBe` Just (Unlinked (reason "誤った関連付け"))
        it "allows linking the same pair again after unlinking" $
            shouldAccept (run s (LinkEvidence (lnk 2) (fact 1) (evd 1)))
        it "rejects unlinking twice" $
            run s (UnlinkEvidence (lnk 1) why) `shouldRejectWith` AlreadyUnlinked (lnk 1)
        it "rejects an unknown link" $
            run s (UnlinkEvidence (lnk 9) why) `shouldRejectWith` LinkNotFound (lnk 9)

    describe "WaiveEvidence（FR-EVD-007, FR-TRC-025）：不要・取得不能・未登録を区別する" $ do
        it "a subject without evidence or waiver is NoEvidence" $
            deriveSubjectEvidenceStatus (fact 1) (stateFrom registered) `shouldBe` NoEvidence
        it "a linked subject is Evidenced with its evidence" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]))
                `shouldBe` Evidenced [evd 1]
        it "a waived subject keeps the kind and reason" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom [WaiveEvidence (lnk 1) (fact 1) Unobtainable (reason "紛失・再発行不可")])
                `shouldBe` Waived Unobtainable (reason "紛失・再発行不可")
        it "evidence found later takes precedence over an earlier waiver" $
            deriveSubjectEvidenceStatus
                (fact 1)
                ( stateFrom
                    ( registered
                        <> [WaiveEvidence (lnk 1) (fact 1) Unobtainable why, LinkEvidence (lnk 2) (fact 1) (evd 1)]
                    )
                )
                `shouldBe` Evidenced [evd 1]
        it "a revoked waiver no longer counts" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom [WaiveEvidence (lnk 1) (fact 1) NotRequired why, RevokeWaiver (lnk 1) why])
                `shouldBe` NoEvidence
        it "retains the revoked waiver and permits a new declaration with a fresh id" $ do
            let
                st =
                    stateFrom
                        [ WaiveEvidence (lnk 1) (fact 1) NotRequired why
                        , RevokeWaiver (lnk 1) (reason "再調査")
                        , WaiveEvidence (lnk 2) (fact 1) Unobtainable why
                        ]
            waiverStatus <$> findWaiver (lnk 1) st `shouldBe` Just (Revoked (reason "再調査"))
            deriveSubjectEvidenceStatus (fact 1) st `shouldBe` Waived Unobtainable why
        it "rejects waiving an already evidenced subject" $
            run
                (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
                (WaiveEvidence (lnk 2) (fact 1) NotRequired why)
                `shouldRejectWith` SubjectAlreadyEvidenced (fact 1)
        it "rejects a second waiver for the same subject" $
            run
                [WaiveEvidence (lnk 1) (fact 1) NotRequired why]
                (WaiveEvidence (lnk 2) (fact 1) Unobtainable why)
                `shouldRejectWith` AlreadyWaived (lnk 1)
        it "rejects waiving an unknown subject" $
            run [] (WaiveEvidence (lnk 1) (fact 99) NotRequired why)
                `shouldRejectWith` SubjectNotFound (fact 99)
        it "rejects revoking an unknown waiver" $
            run [] (RevokeWaiver (lnk 1) why) `shouldRejectWith` WaiverNotFound (lnk 1)
        it "rejects revoking twice" $
            run
                [WaiveEvidence (lnk 1) (fact 1) NotRequired why, RevokeWaiver (lnk 1) why]
                (RevokeWaiver (lnk 1) why)
                `shouldRejectWith` AlreadyRevoked (lnk 1)
        it "FR-EVD-007 distinguishes not required, unobtainable, not yet obtained, lost and missing" $ do
            let
                kinds = [NotRequired, Unobtainable, NotYetObtained, Lost, LegalExceptionApplied exceptionRule]
                st = stateFrom [WaiveEvidence (lnk n) (fact n) k why | (n, k) <- zip [1 ..] kinds]
            map (\n -> deriveSubjectEvidenceStatus (fact n) st) [1 .. 6]
                `shouldBe` map (`Waived` why) kinds <> [NoEvidence]
        it "FR-EVD-007 records the adopted rule and version of a legal exception" $
            fmap
                waiverKind
                ( findWaiver
                    (lnk 1)
                    (stateFrom [WaiveEvidence (lnk 1) (fact 1) (LegalExceptionApplied exceptionRule) why])
                )
                `shouldBe` Just (LegalExceptionApplied exceptionRule)
        it "FR-RUL-005 rejects a legal exception whose rule version the book has not adopted" $ do
            let
                unknown = LegalRuleRef exceptionId (ruleVer 3) PrimarySourceChecked
            run [] (WaiveEvidence (lnk 1) (fact 1) (LegalExceptionApplied unknown) why)
                `shouldRejectWith` UnadoptedLegalRule unknown
        it "FR-RUL-005 rejects a legal exception that claims a status the adopted rule does not have" $ do
            let
                claimed = LegalRuleRef exceptionId (ruleVer 2) PrimarySourceChecked
            run [] (WaiveEvidence (lnk 1) (fact 1) (LegalExceptionApplied claimed) why)
                `shouldRejectWith` UnadoptedLegalRule claimed
        it "FR-RUL-003 rejects a legal exception that rests on a draft rule" $
            run [] (WaiveEvidence (lnk 1) (fact 1) (LegalExceptionApplied draftExceptionRule) why)
                `shouldRejectWith` DraftLegalRule draftExceptionRule
        it "E7 keeps a legal exception waiver revocable like any other" $
            run
                [WaiveEvidence (lnk 1) (fact 1) (LegalExceptionApplied exceptionRule) why]
                (RevokeWaiver (lnk 1) why)
                `shouldSatisfy` either (const False) (not . null)
        it "waiver ids and link ids share one id space" $
            run
                (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
                (WaiveEvidence (lnk 1) (fact 2) NotRequired why)
                `shouldRejectWith` DuplicateLinkId (lnk 1)
