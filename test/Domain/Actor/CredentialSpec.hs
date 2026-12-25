-- | パスキーの追加と所有の証明（AU12・AU13）のテスト。
module Domain.Actor.CredentialSpec (spec) where

import Test.Hspec

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (reason, shouldAccept, shouldRejectWith)


spec :: Spec
spec = do
    describe "パスキーの追加と所有の証明（AU12・AU13、FR-ACT-002）" $ do
        it "AU13 利用者の最初のパスキーは、ApprovalOptional なら承認なしに、端末の署名と所有の証明で足せる" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg -> do
                let
                    added = decide (withProof 1 (ctxAt (Epoch 1))) (AddCredential alice (newCred 1)) reg
                added `shouldBe` Right [CredentialAdded alice (newCred 1)]
                withRegistry (run (withProof 1 (ctxAt (Epoch 1))) (AddCredential alice (newCred 1)) reg) $ \reg' -> do
                    (map credentialId . activeCredentialsAt (Epoch 1) <$> findActor alice reg') `shouldBe` Just []
                    (map credentialId . activeCredentialsAt (Epoch 2) <$> findActor alice reg')
                        `shouldBe` Just [credOf 1]

        it "AU12 所有の証明のないパスキーの追加を拒否する" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg ->
                decide (ctxAt (Epoch 1)) (AddCredential alice (newCred 1)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 1)

        it "AU12 別の公開鍵・別の Tx・別の組織・UV のない証明を拒否する" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg -> do
                let
                    tryProof p = decide ((ctxAt (Epoch 1)) {ctxProofs = [p]}) (AddCredential alice (newCred 1)) reg
                tryProof (signedWith (keyOf 9) (proofFor 1)) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (assertion org 1 (sha256Text "another tx"))
                    `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (assertion otherOrg 1 proofDigest) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (unverified (proofFor 1)) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (proofFor 2) `shouldRejectWith` CredentialProofInvalid (credOf 1)

        it "AU13 すでにパスキーを持つ利用者へ、権限なしにパスキーを足せない（ApprovalOptional でも）" $
            withRegistry seeded $ \reg ->
                decide (withProof 3 (ctxAt e4)) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU13 他の Member の承認では、他人にパスキーを足せない"
            $ withRegistry
                ( seeded
                    >>= run (ctxAt e4) (RegisterActor carol "Carol" Member)
                    >>= run (withProof 4 (ctxAt e5)) (AddCredential carol (newCred 4))
                )
            $ \reg ->
                decide (approvedBy reg carol 4 (withProof 3 (ctxAt (Epoch 6)))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU13 本人の既存のパスキー、または Owner の承認があれば足せる" $
            withRegistry seeded $ \reg -> do
                shouldAccept
                    (decide (approvedBy reg bob 2 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg)
                shouldAccept
                    (decide (approvedBy reg alice 1 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg)

        it "AU12 足すパスキー自身の承認は権限にならない（自分を登録する Tx を認可できない）" $
            withRegistry seeded $ \reg -> do
                verifyApproval reg e4 (txDigest e4) bob (assertion org 3 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 3)
                decide (approvedBy reg bob 3 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU5 ApprovalRequired では、最初のパスキーでも承認なしに足せない" $
            withRegistry (required >>= run (approvedBy' alice 1 e5) (RegisterActor carol "Carol" Member)) $ \reg -> do
                decide (withProof 4 (ctxAt (Epoch 6))) (AddCredential carol (newCred 4)) reg
                    `shouldRejectWith` ApprovalMissing
                shouldAccept
                    ( decide
                        (approvedBy reg alice 1 (withProof 4 (ctxAt (Epoch 6))))
                        (AddCredential carol (newCred 4))
                        reg
                    )

        it "他の利用者が使っている credential は足せず、空のラベルを拒否する" $
            withRegistry seeded $ \reg -> do
                decide (approvedBy reg alice 1 (withProof 2 (ctxAt e4))) (AddCredential alice (newCred 2)) reg
                    `shouldRejectWith` CredentialAlreadyRegistered (credOf 2)
                decide
                    (approvedBy reg alice 1 (withProof 5 (ctxAt e4)))
                    (AddCredential alice (newCred 5) {newCredentialLabel = ""})
                    reg
                    `shouldRejectWith` EmptyCredentialLabel

        it "停止した利用者にパスキーを足せない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg ->
                decide (approvedBy reg alice 1 (withProof 3 (ctxAt e5))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` RetiredActor bob
    where
        approvedBy' a n e = either (const (ctxAt e)) (\reg -> approvedBy reg a n (ctxAt e)) required
