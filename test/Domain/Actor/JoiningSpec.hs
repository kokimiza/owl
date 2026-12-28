-- | 招待による参加と復旧（AU7・AU9）のテスト。
module Domain.Actor.JoiningSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (mkId, reason, shouldAccept, shouldRejectWith)


spec :: Spec
spec = do
    describe "招待による参加（AU9、FR-ACT-009）" $ do
        let
            invitation = mkId 60
            invite who = InviteActor invitation who (invitationKeyOf secret)
            -- 新しい利用者は、招待と同じ記録で登録する
            welcoming who expires reg =
                run (ctxAt e4) (RegisterActor who "Carol" Member) reg >>= run (ctxAt e4) (invite who expires)
            invited = seeded >>= welcoming carol (hours 24)
            joinCtx n = withProof n ((ctxAt e5) {ctxRecordedAt = hours 1})
            joiningWith s i who n = JoinActor i (signJoining s org i who (newCred n)) who (newCred n)
            joining = joiningWith secret invitation
            keysOf who reg = map credentialId . activeCredentialsAt (Epoch 6) <$> findActor who reg
            statusIn reg = invitationStatus <$> findInvitation invitation reg

        it "AC-105 AU9 招待した側が登録した名前と役割のまま、パスキーが足される" $
            withRegistry (invited >>= run (joinCtx 4) (joining carol 4)) $ \reg -> do
                (actorName <$> findActor carol reg) `shouldBe` Just "Carol"
                (findActor carol reg >>= roleAt (Epoch 6)) `shouldBe` Just Member
                keysOf carol reg `shouldBe` Just [credOf 4]
                statusIn reg `shouldBe` Just InvitationUsed

        it "AU9 参加の記録は、利用者を登録せず、招待の秘密も含まない" $
            withRegistry invited $ \reg -> do
                let
                    signed = signJoining secret org invitation carol (newCred 4)
                decide (joinCtx 4) (joining carol 4) reg
                    `shouldBe` Right [ActorJoined invitation signed, CredentialAdded carol (newCred 4)]
                joiningSignatureBytes signed `shouldSatisfy` (not . BS.isInfixOf (invitationSecretBytes secret))
                (invitationKeyBytes . invitationKey <$> findInvitation invitation reg)
                    `shouldSatisfy` (/= Just (invitationSecretBytes secret))
                show secret `shouldBe` "<招待の秘密>"

        it "AU13 招待なら、すでにパスキーを持つ利用者にも承認なしで足せる" $
            withRegistry (seeded >>= run (ctxAt e4) (invite bob (hours 24)) >>= run (joinCtx 3) (joining bob 3)) $ \reg ->
                keysOf bob reg `shouldBe` Just [credOf 2, credOf 3]

        it "AU9 ApprovalRequired でも、権限は招待が示す"
            $ withRegistry
                ( required
                    >>= run (approvedBy' alice 1 e5) (RegisterActor carol "Carol" Member)
                    >>= run (approvedBy' alice 1 e5) (invite carol (hours 24))
                )
            $ \reg ->
                shouldAccept
                    (decide (withProof 4 ((ctxAt (Epoch 6)) {ctxRecordedAt = hours 1})) (joining carol 4) reg)

        it "AC-105 AU9 招待の鍵で署名していないもの・期限切れ・未知の招待を拒否する" $
            withRegistry invited $ \reg -> do
                decide (joinCtx 4) (joiningWith otherSecret invitation carol 4) reg
                    `shouldRejectWith` InvitationInvalid SecretMismatch
                decide ((joinCtx 4) {ctxRecordedAt = hours 24}) (joining carol 4) reg
                    `shouldRejectWith` InvitationInvalid InvitationExpired
                decide (joinCtx 4) (joiningWith secret (mkId 61) carol 4) reg
                    `shouldRejectWith` InvitationInvalid InvitationUnknown

        it "AU9 ほかの組織・招待・利用者・パスキーへの署名を写しても、参加できない" $
            withRegistry invited $ \reg ->
                for_
                    [ signJoining secret otherOrg invitation carol (newCred 4)
                    , signJoining secret org (mkId 61) carol (newCred 4)
                    , signJoining secret org invitation bob (newCred 4)
                    , signJoining secret org invitation carol (newCred 5)
                    , signJoining secret org invitation carol (newCred 4) {newCredentialKey = keyOf 5}
                    ]
                    \copied ->
                        decide (joinCtx 4) (JoinActor invitation copied carol (newCred 4)) reg
                            `shouldRejectWith` InvitationInvalid SecretMismatch

        it "AC-105 AU9 使用済みの招待で二度参加できない" $
            withRegistry (invited >>= run (joinCtx 4) (joining carol 4)) $ \reg ->
                decide ((joinCtx 5) {ctxEpoch = Epoch 6}) (joining carol 5) reg
                    `shouldRejectWith` InvitationInvalid InvitationConsumed

        it "AU9 参加する側は、招待された利用者を変えられない" $
            withRegistry invited $ \reg -> do
                -- Owner・ほかの利用者・登録のない識別子
                for_ [alice, bob, mkId 13] \other ->
                    decide (joinCtx 4) (joining other 4) reg
                        `shouldRejectWith` InvitationInvalid TargetMismatch

        it "招待の後に停止した利用者は、参加できない" $
            withRegistry (invited >>= run (ctxAt e5) (RetireActor carol (reason "辞退"))) $ \reg ->
                decide (joinCtx 4) (joining carol 4) reg `shouldRejectWith` RetiredActor carol

        it "AU12 招待による参加も所有の証明を求める" $
            withRegistry invited $ \reg ->
                decide ((joinCtx 4) {ctxProofs = []}) (joining carol 4) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 4)

        it "AU9 期限が発行の前か、24 時間を超える招待を発行できない" $
            withRegistry seeded $ \reg -> do
                decide (ctxAt e4) (invite bob t0) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid
                decide (ctxAt e4) (invite bob (hours 24.01)) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid

        it "AU5 ApprovalRequired では、招待の発行に Owner の承認を求める" $
            withRegistry required $ \reg -> do
                decide (ctxAt e5) (invite bob (hours 24)) reg
                    `shouldRejectWith` ApprovalMissing
                decide (approvedBy reg bob 2 (ctxAt e5)) (invite bob (hours 24)) reg
                    `shouldRejectWith` ApproverNotPermitted bob

        it "同じ招待 ID を二度発行できず、登録のない利用者・停止した利用者を招けない" $
            withRegistry (invited >>= run (ctxAt e5) (RetireActor bob (reason "退職"))) $ \reg -> do
                let
                    at6 = ctxAt (Epoch 6)
                    inviteAs i who = InviteActor i who (invitationKeyOf secret) (hours 24)
                decide at6 (inviteAs invitation carol) reg
                    `shouldRejectWith` InvitationAlreadyIssued invitation
                decide at6 (inviteAs (mkId 62) bob) reg `shouldRejectWith` RetiredActor bob
                decide at6 (inviteAs (mkId 62) (mkId 13)) reg `shouldRejectWith` UnknownActor (mkId 13)

        describe "取り消し" do
            let
                why = reason "コードを別の人に送った"
                withdrawing = WithdrawInvitation invitation why
                withdrawn = invited >>= run (ctxAt e5) withdrawing
            it "AU9 取り消した招待では、期限の前でも参加できない。理由と、登録した利用者は残る" $
                withRegistry withdrawn $ \reg -> do
                    decide ((joinCtx 4) {ctxEpoch = Epoch 6}) (joining carol 4) reg
                        `shouldRejectWith` InvitationInvalid InvitationWithdrawn
                    statusIn reg `shouldBe` Just (InvitationWithdrawnFor why)
                    (actorName <$> findActor carol reg) `shouldBe` Just "Carol"
            it "取り消した後も、新しい招待で参加できる"
                $ withRegistry
                    ( withdrawn
                        >>= run
                            (ctxAt (Epoch 6))
                            (InviteActor (mkId 61) carol (invitationKeyOf otherSecret) (hours 24))
                    )
                $ \reg ->
                    shouldAccept $
                        decide
                            ((joinCtx 4) {ctxEpoch = Epoch 7})
                            (joiningWith otherSecret (mkId 61) carol 4)
                            reg
            it "知らない招待・使用済みの招待・取り消し済みの招待は、取り消せない" do
                withRegistry seeded $ \reg ->
                    decide (ctxAt e4) withdrawing reg `shouldRejectWith` InvitationInvalid InvitationUnknown
                withRegistry (invited >>= run (joinCtx 4) (joining carol 4)) $ \reg ->
                    decide (ctxAt (Epoch 6)) withdrawing reg
                        `shouldRejectWith` InvitationInvalid InvitationConsumed
                withRegistry withdrawn $ \reg ->
                    decide (ctxAt (Epoch 6)) withdrawing reg
                        `shouldRejectWith` InvitationInvalid InvitationWithdrawn
            it "AU5 ApprovalRequired では、取り消しにも Owner の承認を求める" $
                withRegistry (required >>= run (approvedBy' alice 1 e5) (invite bob (hours 24))) $ \reg -> do
                    decide (ctxAt (Epoch 6)) withdrawing reg `shouldRejectWith` ApprovalMissing
                    shouldAccept (decide (approvedBy reg alice 1 (ctxAt (Epoch 6))) withdrawing reg)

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
