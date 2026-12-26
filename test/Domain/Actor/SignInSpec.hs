-- | サインイン（設計書 6.25.3、AU10・AU11）のテスト。
module Domain.Actor.SignInSpec (spec) where

import Data.Time.Clock (addUTCTime)
import Test.Hspec

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (mkId, reason, shouldAccept, shouldRejectWith)


spec :: Spec
spec = do
    describe "サインイン（AU10・AU11、FR-ACT-010）" $ do
        let
            session = mkId 40
            terms e =
                SessionTerms {
                    termsSession = session
                    , termsActor = alice
                    , termsBook = book
                    , termsPeer = peerA
                    , termsStartedAt = t0
                    , termsExpiresAt = hours 8
                    , termsEpoch = e
                    }
            signIn t n = SignIn t (assertion org n (sessionDigest org t))
            signedIn = seeded >>= run (ctxAt e4) (signIn (terms e4) 1)
            claimAt e peer time = verifyClaim' (ClaimContext e peer time) (SignedIn alice session)
            verifyClaim' c cl reg = verifyClaim reg c cl Nothing

        it "AU10 サインインしたセッションで、同じ端末・期限内の Tx を受け付ける" $
            withRegistry signedIn $ \reg ->
                claimAt e5 peerA (hours 1) reg `shouldBe` Right ()

        it "AU10 別の端末の Tx を拒否する" $
            withRegistry signedIn $ \reg ->
                claimAt e5 peerB (hours 1) reg `shouldRejectWith` SessionInvalid SessionOtherPeer

        it "AU10 期限の外の Tx を拒否する（開始の前・期限の時刻ちょうど）" $
            withRegistry signedIn $ \reg -> do
                claimAt e5 peerA (hours (-1)) reg `shouldRejectWith` SessionInvalid SessionOutsidePeriod
                claimAt e5 peerA (hours 8) reg `shouldRejectWith` SessionInvalid SessionOutsidePeriod
                claimAt e5 peerA (hours 7.99) reg `shouldBe` Right ()

        it "AU6 AU10 端末のサインインを、登録簿でも有効なときだけ使い、ほかは本人確認のない段に下げる" $ do
            let
                kept = LocalSession alice session (hours 8)
                claimed time peer local chosen usual reg = chooseClaim time e5 peer reg local chosen usual
                signed = Just (SignedIn alice session)
            withRegistry signedIn $ \reg -> do
                claimed (hours 1) peerA (Just kept) Nothing Nothing reg `shouldBe` signed
                claimed (hours 1) peerA (Just kept) (Just alice) (Just bob) reg `shouldBe` signed
                -- 端末のファイルの期限を延ばしても、帳簿の期限を超えられない
                claimed (hours 9) peerA (Just kept {localSessionExpiresAt = hours 99}) Nothing Nothing reg
                    `shouldBe` Nothing
                claimed (hours 2) peerA (Just kept {localSessionExpiresAt = hours 1}) Nothing Nothing reg
                    `shouldBe` Nothing
                claimed (hours 1) peerB (Just kept) Nothing (Just alice) reg `shouldBe` Just (Registered alice)
                claimed (hours 1) peerA (Just kept {localSessionActor = bob}) Nothing Nothing reg `shouldBe` Nothing
                -- 利用者を選んだときは、別の利用者のサインインを使わない
                claimed (hours 1) peerA (Just kept) (Just bob) (Just alice) reg `shouldBe` Just (Registered bob)
                claimed (hours 1) peerA Nothing (Just carol) (Just alice) reg `shouldBe` Nothing
                claimed (hours 1) peerA Nothing Nothing Nothing reg `shouldBe` Nothing
            withRegistry (signedIn >>= run (ctxAt e5) (SignOut session)) $ \reg ->
                claimed (hours 1) peerA (Just kept) Nothing (Just alice) reg `shouldBe` Just (Registered alice)

        it "AU6 AU10 求めた長さが上限を超えれば上限で終わり、終わった後はサインインの段を残さない" $ do
            sessionEnd (3600 * 3) t0 `shouldBe` hours 3
            sessionEnd (3600 * 99) t0 `shouldBe` addUTCTime maxSessionLength t0
            withoutSession (SignedIn alice session) `shouldBe` Registered alice
            map withoutSession [Registered bob, Declared "x"] `shouldBe` [Registered bob, Declared "x"]

        it "6.25.5 希望の利用者、Owner の順で承認する利用者を選び、サインインする利用者は一人に決まるときだけ選ぶ" $ do
            withRegistry seeded $ \reg -> do
                chooseApprover reg e4 (Just bob) `shouldBe` Just bob
                chooseApprover reg e4 Nothing `shouldBe` Just alice
                chooseApprover reg e4 (Just carol) `shouldBe` Just alice
                chooseSigner reg e4 Nothing `shouldBe` Nothing
                chooseSigner reg e4 (Just bob) `shouldBe` Just bob
                chooseSigner reg e4 (Just carol) `shouldBe` Nothing
                -- bob のパスキーが効く前は、alice だけに決まる
                chooseSigner reg (Epoch 3) Nothing `shouldBe` Just alice
                chooseApprover reg (Epoch 0) Nothing `shouldBe` Nothing

        it "6.25.5 承認する利用者は登録の順ではなく Owner を優先し、Owner にパスキーがなければほかの利用者にする" $ do
            let
                bobOwns = [(plain, RegisterActor bob "Bob" Owner), (plain, RegisterActor alice "Alice" Member)]
                withKey a n = (const (withProof n), AddCredential a (newCred n))
            withRegistry (runAll (bobOwns <> [withKey bob 2, withKey alice 1])) $ \reg ->
                chooseApprover reg e4 Nothing `shouldBe` Just bob
            withRegistry (runAll (bobOwns <> [withKey alice 1])) $ \reg ->
                chooseApprover reg e4 Nothing `shouldBe` Just alice

        it "AU10 祖先にないセッションを拒否する" $
            withRegistry seeded $ \reg ->
                claimAt e5 peerA (hours 1) reg `shouldRejectWith` SessionInvalid SessionUnknown

        it "AU10 他の利用者のセッションを名乗れない" $
            withRegistry signedIn $ \reg ->
                verifyClaim reg (ClaimContext e5 peerA (hours 1)) (SignedIn bob session) Nothing
                    `shouldRejectWith` SessionInvalid SessionOtherActor

        it "AU10 サインアウトの後のセッションを拒否する" $
            withRegistry (signedIn >>= run (ctxAt e5) (SignOut session)) $ \reg ->
                claimAt (Epoch 6) peerA (hours 2) reg `shouldRejectWith` SessionInvalid SessionEnded

        it "AU4 AU10 停止したパスキーで始めたセッションは、停止の後の Tx で無効になり、端末もサインインの段を使わない" $
            withRegistry (signedIn >>= run (ctxAt e5) (RevokeCredential alice (credOf 1) (reason "紛失"))) $ \reg -> do
                claimAt (Epoch 6) peerA (hours 2) reg `shouldRejectWith` RevokedCredential (credOf 1)
                -- 停止の前の Epoch の Tx は、受信の境界（'Domain.Book.Revocation'）が判断する
                claimAt e5 peerA (hours 2) reg `shouldBe` Right ()
                chooseClaim
                    (hours 2)
                    (Epoch 6)
                    peerA
                    reg
                    (Just (LocalSession alice session (hours 8)))
                    Nothing
                    Nothing
                    `shouldBe` Nothing

        it "AU4 停止した利用者のセッションは、停止の後の Tx で無効になる" $
            withRegistry (signedIn >>= run (approvedBy' alice 1 e5) (RetireActor alice (reason "退職"))) $ \reg ->
                claimAt (Epoch 6) peerA (hours 2) reg `shouldRejectWith` RetiredActor alice

        it "AU11 サインイン中でも、承認がなければ重要な操作は確定しない" $
            withRegistry (required >>= run (ctxAt e5) (signIn (terms e5) 1)) $ \reg -> do
                claimAt (Epoch 6) peerA (hours 1) reg `shouldBe` Right ()
                authorizeOperation reg (Epoch 6) PeriodClosing Nothing `shouldRejectWith` ApprovalMissing

        it "AU10 セッションの条件が Tx と違えば拒否する（端末・帳簿・Epoch・開始）" $
            withRegistry seeded $ \reg -> do
                let
                    reject t = decide (ctxAt e4) (signIn t 1) reg `shouldRejectWith` SessionInvalid SessionTermsMismatch
                reject (terms e4) {termsPeer = peerB}
                reject (terms e4) {termsBook = mkId 77}
                reject (terms e5)
                reject (terms e4) {termsStartedAt = hours 1, termsExpiresAt = hours 2}

        it "AU10 期限が開始の前か、12 時間を超えるセッションを拒否する" $
            withRegistry seeded $ \reg -> do
                let
                    reject t = decide (ctxAt e4) (signIn t 1) reg `shouldRejectWith` SessionInvalid SessionPeriodInvalid
                    accept t = shouldAccept (decide (ctxAt e4) (signIn t 1) reg)
                reject (terms e4) {termsExpiresAt = t0}
                reject (terms e4) {termsExpiresAt = hours 12.01}
                accept (terms e4) {termsExpiresAt = hours 12}

        it "AU10 別のセッションの条件への署名を拒否する" $
            withRegistry seeded $ \reg ->
                decide
                    (ctxAt e4)
                    (SignIn (terms e4) (assertion org 1 (sessionDigest org (terms e4) {termsExpiresAt = hours 9})))
                    reg
                    `shouldRejectWith` ApprovalInvalid OtherChallenge

        it "AU10 停止したパスキーではサインインできない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                let
                    t = (terms e5) {termsActor = bob}
                decide (ctxAt e5) (SignIn t (assertion org 2 (sessionDigest org t))) reg
                    `shouldRejectWith` RevokedCredential (credOf 2)

        it "同じセッション ID で二度サインインできない" $
            withRegistry signedIn $ \reg -> do
                let
                    t = terms e5
                decide (ctxAt e5) (SignIn t (assertion org 1 (sessionDigest org t))) reg
                    `shouldRejectWith` SessionAlreadyStarted session

        it "サインアウトは、同じ端末の、終わっていないセッションだけ" $
            withRegistry signedIn $ \reg -> do
                decide (ctxAt e5) {ctxPeer = peerB} (SignOut session) reg
                    `shouldRejectWith` SessionInvalid SessionOtherPeer
                decide (ctxAt e5) (SignOut (mkId 41)) reg `shouldRejectWith` SessionInvalid SessionUnknown
                either
                    (const (expectationFailure "signout"))
                    (\r -> decide (ctxAt (Epoch 6)) (SignOut session) r `shouldRejectWith` SessionInvalid SessionEnded)
                    (run (ctxAt e5) (SignOut session) reg)

        it "サインインの記録はセッションの条件と証拠を残す" $
            withRegistry signedIn $ \reg ->
                (sessionStart <$> findSession session reg) `shouldBe` Just (SessionStart (terms e4) (evidenceOf 1))
    where
        approvedBy' a n e = either (const (ctxAt e)) (\reg -> approvedBy reg a n (ctxAt e)) required
