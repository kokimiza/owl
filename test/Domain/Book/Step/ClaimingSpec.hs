-- | 使うと書く権限の選び方（eyrie の設計書 8.11）。
module Domain.Book.Step.ClaimingSpec (spec) where

import Data.Foldable (for_, toList)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (ActorClaim (..), Operation (PeriodClosing))
import Domain.Actor.Registry (ActorEvent (..), ApprovalPolicy (..), PasskeyEvidence (..))
import Domain.Authority
import Domain.Authority.Carried (Basis (..))
import Domain.Authority.Recorded (Name (..), Unmatched (..), requiredOf)
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book.Step
import Domain.Book.Step.Claiming
import Domain.Book.Step.Directory (noDirectory)
import Domain.Event
import Domain.Membership (MemberRole (Bookkeeper))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.History
import Support.Personnel hiding (put)


spec :: Spec
spec = describe "使うと書く権限" do
    created <- runIO bookCreated
    (closing, daily) <- runIO do
        rich <- richHistory
        closed <- closingHistory
        let
            events = foldMap (foldMap (toList . snd) . historyTxs) [rich, closed]
        (,)
            <$> expectJust "締めの記録" (firstClosing events)
            <*> expectJust "ふつうの記録" (firstEntry events)
    let
        history = settledBook created
        strict =
            history
                <> [written history 10 [0 .. 3] approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)]]
        chosen now known device' actor events = do
            let
                basis = basisAfter now known []
            claim <-
                either (const (Left (NotAllowed []))) Right (claimAs (standing basis) device' actor Nothing Nothing)
            leastUses (standpointFor now known events) events noDirectory claim
        standpointFor now known events uses' =
            Standpoint
                20
                (`elem` known)
                (SaidToBe "owner")
                checkedNow
                ( Backing
                    (basisAfter now known []) {used = uses'}
                    (either (const []) (map (fulfilling 20)) (requiredOf (basisAfter now known []) {used = uses'} events))
                )
                (mkId 20)
        whenOptional = chosen history [0 .. 3]
        whenRequired = chosen strict ([0 .. 3] <> [10])
        named = declaredUser "owner"
        byPasskey = User (Approved alice (PasskeyEvidence aliceKey "" "" ""))
        only = Map.fromList . map (fmap Set.fromList)
        onPhone = fst thePhone

    it "FR-DST-002 ふつうの記帳には、端末の記帳の権限だけを使う" do
        whenOptional phone named [daily] `shouldBe` Right (only [(onPhone, [DeviceOf phone, Write])])
        whenOptional laptop named [daily]
            `shouldBe` Right (only [(fst theLaptop, [DeviceOf laptop, Write])])

    it "FR-ACT-005 承認の要る操作を承認なしで書くときだけ、許しを使う" $
        whenOptional phone named [closing]
            `shouldBe` Right (only [(onPhone, [DeviceOf phone, Write]), (fst theWaiver, [Unattended])])

    it "FR-ACT-005 パスキーで承認していれば、許しも、要らない Owner の権限も使わない" $
        for_ [whenOptional, whenRequired] \choose ->
            choose phone byPasskey [closing]
                `shouldBe` Right
                    ( only
                        [ (onPhone, [DeviceOf phone, Write])
                        , (fst asAlice, [PersonOf alice])
                        , (fst aliceSigns, [PasskeyOf alice aliceKey])
                        ]
                    )

    it "FR-DST-011 端末の変更には、端末の管理と Owner の承認を使い、記帳の権限は使わない" $
        whenRequired phone byPasskey [adding 51 (mkId 5) 5 Bookkeeper]
            `shouldBe` Right
                ( only
                    [ (onPhone, [DeviceOf phone, Manage])
                    , (fst asAlice, [PersonOf alice, Approve])
                    , (fst aliceSigns, [PasskeyOf alice aliceKey])
                    ]
                )

    it "FR-MEM-002 端末の招待には、端末の管理を使う。承認が任意の帳簿では、許しも使う" $
        whenOptional phone named [invite 70]
            `shouldBe` Right (only [(onPhone, [DeviceOf phone, Manage]), (fst theWaiver, [Unattended])])

    it "FR-ACT-004 並行した登録の確認には、端末の管理と Owner の承認を使う" $
        whenRequired phone byPasskey [ActorEvent (ActorJoiningConfirmed (mkId 60) bobKey (reason "確認"))]
            `shouldBe` Right
                ( only
                    [ (onPhone, [DeviceOf phone, Manage])
                    , (fst asAlice, [PersonOf alice, Approve])
                    , (fst aliceSigns, [PasskeyOf alice aliceKey])
                    ]
                )

    it "AU5 承認が必須なら、許しで代えず、承認がないことを理由に断る" $
        whenRequired phone named [closing] `shouldBe` Left (NeedsApproval PeriodClosing)

    it "FR-ACT-004 登録した利用者として書くだけなら、その利用者に頼るが、権限は使わない" $
        whenOptional phone (User (Registered bob)) [daily]
            `shouldBe` Right (only [(onPhone, [DeviceOf phone, Write]), (fst asBob, [])])

    it "FR-DST-011 登録のない端末と利用者は、名前を挙げて断る" do
        let
            now = standing (basisAfter history [0 .. 3] [])
        claimAs now (mkId 77) named Nothing Nothing `shouldBe` Left (NotStanding (DeviceName (mkId 77)))
        claimAs now phone (User (Registered (mkId 78))) Nothing Nothing
            `shouldBe` Left (NotStanding (PersonName (mkId 78)))
    where
        firstClosing events = lookupFirst [event | event@(ClosingEvent _) <- events]
        firstEntry events = lookupFirst [event | event@(JournalEvent _) <- events]
        lookupFirst = foldr (const . Just) Nothing
