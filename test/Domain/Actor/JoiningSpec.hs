-- | 招待による参加と復旧（AU7・AU9）のテスト。
module Domain.Actor.JoiningSpec (spec) where

import Test.Hspec

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (mkId, reason, shouldAccept, shouldRejectWith)


spec :: Spec
spec = do
    describe "招待による参加（AU9、FR-ACT-009）" $ do
        let
            invitation = mkId 60
            invite target expires = InviteActor invitation target (hashInvitationSecret secret) expires
            invited target = seeded >>= run (ctxAt e4) (invite target (hours 24))
            joinCtx n = withProof n ((ctxAt e5) {ctxRecordedAt = hours 1})

        it "AC-105 AU9 新しい利用者として参加し、名前と役割は招待のとおりになる"
            $ withRegistry
                ( invited (NewActor "Carol" Member)
                    >>= run (joinCtx 4) (JoinActor invitation secret carol (newCred 4))
                )
            $ \reg -> do
                (actorName <$> findActor carol reg) `shouldBe` Just "Carol"
                (findActor carol reg >>= roleAt (Epoch 6)) `shouldBe` Just Member
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor carol reg)
                    `shouldBe` Just [credOf 4]
                (isInvitationConsumed <$> findInvitation invitation reg) `shouldBe` Just True

        it "AU9 招待の記録に秘密そのものは残らない（ハッシュだけ）" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                (invitationSecretHash <$> findInvitation invitation reg)
                    `shouldBe` Just (hashInvitationSecret secret)

        it "AU13 招待なら、すでにパスキーを持つ利用者にも承認なしで足せる"
            $ withRegistry
                (invited (ExistingActor bob) >>= run (joinCtx 3) (JoinActor invitation secret bob (newCred 3)))
            $ \reg ->
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor bob reg)
                    `shouldBe` Just [credOf 2, credOf 3]

        it "AU9 ApprovalRequired でも、権限は招待が示す"
            $ withRegistry
                (required >>= run (approvedBy' alice 1 e5) (invite (NewActor "Carol" Member) (hours 24)))
            $ \reg ->
                shouldAccept
                    ( decide
                        (withProof 4 ((ctxAt (Epoch 6)) {ctxRecordedAt = hours 1}))
                        (JoinActor invitation secret carol (newCred 4))
                        reg
                    )

        it "AC-105 AU9 秘密の不一致・期限切れ・未知の招待を拒否する" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg -> do
                decide (joinCtx 4) (JoinActor invitation otherSecret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid SecretMismatch
                decide ((joinCtx 4) {ctxRecordedAt = hours 24}) (JoinActor invitation secret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid InvitationExpired
                decide (joinCtx 4) (JoinActor (mkId 61) secret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid InvitationUnknown

        it "AC-105 AU9 使用済みの招待で二度参加できない"
            $ withRegistry
                ( invited (NewActor "Carol" Member)
                    >>= run (joinCtx 4) (JoinActor invitation secret carol (newCred 4))
                )
            $ \reg ->
                decide ((joinCtx 5) {ctxEpoch = Epoch 6}) (JoinActor invitation secret (mkId 13) (newCred 5)) reg
                    `shouldRejectWith` InvitationInvalid InvitationConsumed

        it "AU9 参加する側は対象を変えられない（別の利用者へのパスキーの追加・既存の利用者として新規参加）" $ do
            withRegistry (invited (ExistingActor bob)) $ \reg ->
                decide (joinCtx 3) (JoinActor invitation secret alice (newCred 3)) reg
                    `shouldRejectWith` InvitationInvalid TargetMismatch
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                decide (joinCtx 3) (JoinActor invitation secret bob (newCred 3)) reg
                    `shouldRejectWith` ActorAlreadyRegistered bob

        it "AU12 招待による参加も所有の証明を求める" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                decide ((joinCtx 4) {ctxProofs = []}) (JoinActor invitation secret carol (newCred 4)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 4)

        it "AU9 期限が発行の前か、24 時間を超える招待を発行できない" $
            withRegistry seeded $ \reg -> do
                decide (ctxAt e4) (invite (NewActor "Carol" Member) t0) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid
                decide (ctxAt e4) (invite (NewActor "Carol" Member) (hours 24.01)) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid

        it "AU5 ApprovalRequired では、招待の発行に Owner の承認を求める" $
            withRegistry required $ \reg -> do
                decide (ctxAt e5) (invite (NewActor "Carol" Member) (hours 24)) reg
                    `shouldRejectWith` ApprovalMissing
                decide (approvedBy reg bob 2 (ctxAt e5)) (invite (NewActor "Carol" Member) (hours 24)) reg
                    `shouldRejectWith` ApproverNotPermitted bob

        it "同じ招待 ID を二度発行できず、停止した利用者への招待・空の名前を拒否する" $
            withRegistry (invited (NewActor "Carol" Member) >>= run (ctxAt e5) (RetireActor bob (reason "退職"))) $ \reg -> do
                let
                    at6 = ctxAt (Epoch 6)
                decide at6 (invite (NewActor "Dave" Member) (hours 24)) reg
                    `shouldRejectWith` InvitationAlreadyIssued invitation
                decide at6 (InviteActor (mkId 62) (ExistingActor bob) (hashInvitationSecret secret) (hours 24)) reg
                    `shouldRejectWith` RetiredActor bob
                decide at6 (InviteActor (mkId 63) (NewActor "" Member) (hashInvitationSecret secret) (hours 24)) reg
                    `shouldRejectWith` EmptyActorName

    describe "復旧（AU7、FR-ACT-007）" $ do
        it "AU7 Organization Root 鍵の署名がなければ、パスキーを初期化できない" $
            withRegistry required $ \reg ->
                decide (withProof 8 (ctxAt e5)) (RecoverOwner alice (newCred 8)) reg
                    `shouldRejectWith` RecoveryNotAuthorized

        it "AU7 Root 鍵の署名で、古いパスキーを止めて新しいパスキーを足す（承認なしで）"
            $ withRegistry
                (required >>= run ((withProof 8 (ctxAt e5)) {ctxRootSigned = True}) (RecoverOwner alice (newCred 8)))
            $ \reg -> do
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor alice reg)
                    `shouldBe` Just [credOf 8]
                (map credentialRevocation . findCredentials <$> findActor alice reg)
                    `shouldBe` Just [Just (Epoch 6, ResetByRecovery), Nothing]

        it "AU7 復旧は Owner だけで、所有の証明を求める" $
            withRegistry required $ \reg -> do
                decide ((withProof 8 (ctxAt e5)) {ctxRootSigned = True}) (RecoverOwner bob (newCred 8)) reg
                    `shouldRejectWith` RecoveryNotAuthorized
                decide ((ctxAt e5) {ctxRootSigned = True}) (RecoverOwner alice (newCred 8)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 8)
    where
        approvedBy' a n e = either (const (ctxAt e)) (\reg -> approvedBy reg a n (ctxAt e)) required
