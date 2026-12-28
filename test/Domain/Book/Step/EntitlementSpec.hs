-- | 承認が要る操作と、承認を省くときに頼る許し（eyrie の設計書 11.4）。
module Domain.Book.Step.EntitlementSpec (spec) where

import Data.Foldable (for_, toList)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (Operation (..), requiredRoles)
import Domain.Actor.Registry (ActorEvent (..), ApprovalPolicy (..))
import Domain.Authority
import Domain.Authority.Carried (Basis (..))
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book.Authorization (operationsOf)
import Domain.Book.Step
import Domain.Book.Step.Directory (noDirectory)
import Domain.Book.Step.Entitlement (checkEntitlement)
import Domain.Event
import Domain.Reporting (ReportEvent (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.History
import Support.Personnel hiding (put)

import Domain.Actor.Registry qualified as Person


spec :: Spec
spec = describe "承認が要る操作" do
    created <- runIO bookCreated
    events <- runIO do
        rich <- richHistory
        closing <- closingHistory
        pure (foldMap (foldMap (toList . snd) . historyTxs) [rich, closing])
    let
        history = settledBook created
        strict =
            history
                <> [written history 10 [0 .. 3] approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)]]
        checked now known who event =
            checkEntitlement
                ( Standpoint
                    20
                    (`elem` known)
                    (SaidToBe "owner")
                    checkedNow
                    (Backing (basisAfter now known who) [])
                    (mkId 20)
                )
                [event]
                noDirectory
        whenOptional = checked history [0 .. 3]
        whenRequired = checked strict ([0 .. 3] <> [10])
        -- 端末と利用者の変更は、権限の層が決める。招待だけは、イベントを見ないと分からない
        sensitive =
            [ (event, operation)
            | event <- events
            , not (isPersonnel event)
            , operation <- operationsOf event
            ]
        ordinary = [event | event <- events, not (isPersonnel event), null (operationsOf event)]
        asks event = \case
            Left (NeedsApproval operation) -> operation `elem` operationsOf event
            _ -> False

    it "FR-ACT-005 報告書の承認・交付と、納税者の属性の記録・訂正にも、Owner か Member の承認が要る" do
        for_ events \event -> case event of
            ReportEvent (ReportFinalized _) -> operationsOf event `shouldBe` []
            ReportEvent _ -> operationsOf event `shouldBe` [ReportDelivery]
            TaxpayerEvent _ -> operationsOf event `shouldBe` [TaxpayerProfiling]
            _ -> pure ()
        length [() | ReportEvent (ReportApproved _ _) <- events] `shouldSatisfy` (> 0)
        length [() | ReportEvent (ReportIssued _ _) <- events] `shouldSatisfy` (> 0)
        length [() | TaxpayerEvent _ <- events] `shouldSatisfy` (> 0)
        map requiredRoles [ReportDelivery, TaxpayerProfiling]
            `shouldBe` [[Person.Owner, Person.Member], [Person.Owner, Person.Member]]

    it "FR-ACT-005 一覧のすべての操作に、試験の対象になる記録がある" $
        Set.fromList
            (map snd sensitive <> [PeerAdministration, DataKeyRotation, ActorAdministration, BranchResolution])
            `shouldBe` Set.fromList [minBound .. maxBound]

    it "FR-ACT-005 承認を省いた操作は、許しを使ったと記録に残っていなければ断る" $
        for_ (invite 60 : map fst sensitive) \event -> do
            whenOptional [thePhone] event `shouldSatisfy` asks event
            whenOptional [thePhone, theWaiver] event `shouldBe` Right ()
            whenOptional approved event `shouldBe` Right ()

    it "AU5 承認が必須になった後は、許しは使えず、承認が要る" $
        for_ (invite 60 : map fst sensitive) \event -> do
            Map.lookup (fst theWaiver) (active (standingAfter strict ([0 .. 3] <> [10]))) `shouldBe` Nothing
            whenRequired [thePhone] event `shouldSatisfy` asks event
            whenRequired approved event `shouldBe` Right ()

    it "FR-DST-002 普通の記帳は、許しも承認も使わずに書ける" do
        let
            daily = [event | event <- events, isDaily event]
        length daily `shouldSatisfy` (> 20)
        foldMap operationsOf daily `shouldBe` []
        for_ ordinary \event -> do
            whenOptional [theLaptop] event `shouldBe` Right ()
            whenRequired [theLaptop] event `shouldBe` Right ()
    where
        isDaily = \case
            JournalEvent _ -> True
            FactEvent _ -> True
            DecisionEvent _ -> True
            ClearingEvent _ -> True
            EvidenceEvent _ -> True
            ReconciliationEvent _ -> True
            _ -> False
        isPersonnel = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False
        standingAfter now known = standing (basisAfter now known [])
