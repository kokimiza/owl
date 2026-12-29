-- | 承認の検証と操作の権限（設計書 6.25.4・6.25.5）のテスト。
module Domain.Actor.ApprovalSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Book.Authorization (authorizeOwnRecord, operationsIn)
import Domain.Book.Transaction (TxLink (..))
import Domain.Event (DomainEvent (MembershipEvent))
import Domain.Membership
    ( MembershipEvent (DataKeyRotated, OwnerRecovered)
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (Actor (User), declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (assured, mkId, reason, shouldRejectWith)


spec :: Spec
spec = do
    describe "verifyApproval（6.25.4）" $ do
        it "AU4 FR-ACT-004 有効な利用者のパスキーによる、この Tx への承認を受け付ける" $
            withRegistry seeded $ \reg ->
                (approvedRole <$> verifyApproval reg e4 (txDigest e4) alice (assertion org 1 (txDigest e4)))
                    `shouldBe` Right Owner

        it "AU3 FR-ACT-004 別の Tx への承認（チャレンジの違い）を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 1 (txDigest e5))
                    `shouldRejectWith` ApprovalInvalid OtherChallenge

        it "AU3 別の組織の RP ID で作られた承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion otherOrg 1 (txDigest e4))
                    `shouldRejectWith` ApprovalInvalid OtherOrganization

        it "AU3 UV のない承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (unverified (assertion org 1 (txDigest e4)))
                    `shouldRejectWith` ApprovalInvalid UserNotVerified

        it "AU3 登録と違う公開鍵で検証した承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (signedWith (keyOf 9) (assertion org 1 (txDigest e4)))
                    `shouldRejectWith` ApprovalInvalid KeyMismatch

        it "失敗をすべて集める（チャレンジと UV）" $
            withRegistry seeded $ \reg -> do
                let
                    result = verifyApproval reg e4 (txDigest e4) alice (unverified (assertion org 1 (txDigest e5)))
                result `shouldRejectWith` ApprovalInvalid OtherChallenge
                result `shouldRejectWith` ApprovalInvalid UserNotVerified

        it "AU4 未知のパスキーを拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 7 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 7)

        it "AU4 他の利用者のパスキーで、その利用者として承認できない" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 2 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 2)

        it "AU4 未登録の利用者を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) carol (assertion org 1 (txDigest e4))
                    `shouldRejectWith` UnknownActor carol

        it "AU4 登録より前の Epoch の Tx を、その利用者が承認できない" $
            withRegistry seeded $ \reg ->
                verifyApproval reg (Epoch 2) (txDigest (Epoch 2)) bob (assertion org 2 (txDigest (Epoch 2)))
                    `shouldRejectWith` UnknownActor bob

        it "AU12 FR-ACT-002 足した Tx の Epoch では、そのパスキーで承認できない（適用後の Epoch から使える）" $
            withRegistry seeded $ \reg -> do
                verifyApproval reg (Epoch 1) (txDigest (Epoch 1)) alice (assertion org 1 (txDigest (Epoch 1)))
                    `shouldRejectWith` UnknownCredential (credOf 1)
                verifyApproval reg (Epoch 2) (txDigest (Epoch 2)) alice (assertion org 1 (txDigest (Epoch 2)))
                    `shouldSatisfy` isRight

        it "AU4 停止の後の Epoch では拒否し、停止の前の Epoch で作られ遅れて届いた承認は受け入れる" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                verifyApproval reg e5 (txDigest e5) bob (assertion org 2 (txDigest e5))
                    `shouldRejectWith` RevokedCredential (credOf 2)
                verifyApproval reg e4 (txDigest e4) bob (assertion org 2 (txDigest e4)) `shouldSatisfy` isRight

        it "AU4 停止した利用者は、停止の後の Epoch で承認できない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                verifyApproval reg e5 (txDigest e5) bob (assertion org 2 (txDigest e5))
                    `shouldRejectWith` RetiredActor bob
                verifyApproval reg e4 (txDigest e4) bob (assertion org 2 (txDigest e4)) `shouldSatisfy` isRight

    describe "authorizeOperation（6.25.5）" $ do
        it "FR-ACT-005 ApprovalOptional では承認なしで確定できる" $
            withRegistry seeded $ \reg ->
                authorizeOperation reg e4 Redaction Nothing `shouldBe` Right ()

        it "AU5 FR-ACT-005 ApprovalRequired で承認のない重要な操作を拒否する" $
            withRegistry required $ \reg ->
                traverse_
                    (\op -> authorizeOperation reg e5 op Nothing `shouldRejectWith` ApprovalMissing)
                    [minBound .. maxBound]

        it "AU5 方針の変更は、変更した Tx の次の Epoch から効く" $
            withRegistry required $ \reg ->
                authorizeOperation reg e4 Redaction Nothing `shouldBe` Right ()

        it "AU5 求める役割のない承認を拒否し、求める役割の承認を受け付ける" $
            withRegistry required $ \reg -> do
                let
                    member = approvedBy reg bob 2 (ctxAt e5)
                    owner = approvedBy reg alice 1 (ctxAt e5)
                authorizeOperation reg e5 Redaction (ctxApproval member) `shouldRejectWith` ApproverNotPermitted bob
                authorizeOperation reg e5 PeriodClosing (ctxApproval member) `shouldBe` Right ()
                traverse_
                    (\op -> authorizeOperation reg e5 op (ctxApproval owner) `shouldBe` Right ())
                    [minBound .. maxBound]

        it "AU3 別の Epoch で検証した承認を流用できない" $
            withRegistry required $ \reg ->
                authorizeOperation reg e5 Redaction (ctxApproval (approvedBy reg alice 1 (ctxAt e4)))
                    `shouldRejectWith` ApprovalInvalid OtherEpoch

        it "どの操作も Owner は行える" $
            all ((Owner `elem`) . requiredRoles) [minBound .. maxBound] `shouldBe` True

    describe "記録に要る本人確認（6.25.5）" $ do
        let
            -- 鍵の更新（Owner だけ）を含む、分岐の解決（Owner と Member）
            link = Resolves (mkId 1 :| [mkId 2]) [] [mkId 2] "残す系列を選んだ"
            events = [MembershipEvent (DataKeyRotated 2)]
            own draft reg actor = authorizeOwnRecord draft reg e5 actor

        it "AU5 記録のイベントと親子関係の両方から、承認の要る操作を求める" $ do
            operationsIn link events `shouldBe` [BranchResolution, DataKeyRotation]
            operationsIn (Follows (mkId 1)) (events <> events) `shouldBe` [DataKeyRotation]
            operationsIn (Follows (mkId 1)) [] `shouldBe` []
            -- 復旧と同じ記録の鍵の更新は、復旧の鍵が認めるので承認を求めない
            let
                recovered =
                    MembershipEvent
                        ( OwnerRecovered
                            (mkId 3)
                            (assured (mkMemberSigningKey (BS.replicate 32 1)))
                            (assured (mkMemberExchangeKey (BS.replicate 32 2)))
                            (assured (mkOrganizationRootKey (BS.replicate 32 3)))
                            BS.empty
                        )
            operationsIn (Follows (mkId 1)) (recovered : events) `shouldBe` []

        it "AU5 下書きでも、含まれる操作のどれかに役割が足りなければ、確認を求める前に断る" $
            withRegistry required $ \reg -> do
                let
                    draftOf who = own True reg (declaredUser "x") link events (draftApproval reg e5 who)
                draftOf bob `shouldRejectWith` ApproverNotPermitted bob
                draftOf alice `shouldBe` Right ()

        it "AU5 確定では、検証していない承認も、承認した利用者と違う主体も受け付けない" $
            withRegistry required $ \reg -> do
                let
                    verified = ctxApproval (approvedBy reg alice 1 (ctxAt e5))
                    as claim = own False reg (User claim) link events
                as (Approved alice (evidenceOf 1)) verified `shouldBe` Right ()
                as (Approved alice (evidenceOf 1)) (draftApproval reg e5 alice) `shouldRejectWith` ApprovalMissing
                as (Approved bob (evidenceOf 2)) verified `shouldRejectWith` ApprovalMissing
                as (Declared "alice") verified `shouldRejectWith` ApprovalMissing
                as (Approved alice (evidenceOf 1)) Nothing `shouldRejectWith` ApprovalMissing

        it "FR-ACT-005 承認を求める操作のない記録は、承認なしで確定できる" $
            withRegistry required $ \reg ->
                own False reg (declaredUser "x") (Follows (mkId 1)) [] Nothing `shouldBe` Right ()

    describe "記録の主体（6.25.2・6.25.3）" $ do
        it "AU6 FR-ACT-003 主体の段は Declared < Registered < SignedIn < Approved" $
            do
                map
                    claimStrength
                    [Approved alice (evidenceOf 1), Declared "x", SignedIn alice (mkId 40), Registered alice]
                    `shouldBe` [ApprovedClaim, DeclaredClaim, SignedInClaim, RegisteredClaim]
                [DeclaredClaim, RegisteredClaim, SignedInClaim, ApprovedClaim] `shouldBe` [minBound .. maxBound]

        it "AU4 名乗りは受け付け、Registered は登録済みの利用者だけを受け付ける" $
            withRegistry seeded $ \reg -> do
                let
                    c = ClaimContext e4 peerA t0
                verifyClaim reg c (Declared "誰か") Nothing `shouldBe` Right ()
                verifyClaim reg c (Registered alice) Nothing `shouldBe` Right ()
                verifyClaim reg c (Registered carol) Nothing `shouldRejectWith` UnknownActor carol

        it "AU5 Approved は検証済みの承認がなければ受け付けない" $
            withRegistry seeded $ \reg ->
                verifyClaim reg (ClaimContext e4 peerA t0) (Approved alice (evidenceOf 1)) Nothing
                    `shouldRejectWith` ApprovalMissing

        it "AU3 Approved の利用者と、承認した利用者が違えば拒否する" $
            withRegistry seeded $ \reg ->
                verifyClaim
                    reg
                    (ClaimContext e4 peerA t0)
                    (Approved alice (evidenceOf 2))
                    (ctxApproval (approvedBy reg bob 2 (ctxAt e4)))
                    `shouldRejectWith` ApprovalInvalid OtherActor
