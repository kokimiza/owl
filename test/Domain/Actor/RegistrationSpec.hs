-- | 利用者の登録・方針・最後の Owner（設計書 6.25.7、AU1・AU2）のテスト。
module Domain.Actor.RegistrationSpec (spec) where

import Data.Either (isRight)
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll, listOf1, withNumTests)

import Domain.Actor
import Domain.Actor.Fixture
import Domain.Shared.Epoch (Epoch (..), nextEpoch)
import Support.Fixtures (reason, shouldAccept, shouldRejectWith)


spec :: Spec
spec = do
    describe "利用者の登録（6.25.7）" $ do
        it "FR-ACT-001 利用者を登録し、次の Epoch から役割を持つ" $
            withRegistry seeded $ \reg -> do
                (findActor bob reg >>= roleAt (Epoch 3)) `shouldBe` Just Member
                (findActor bob reg >>= roleAt (Epoch 2)) `shouldBe` Nothing

        it "同じ利用者を二度登録できない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (RegisterActor bob "Bob" Member) reg `shouldRejectWith` ActorAlreadyRegistered bob

        it "空の名前を拒否する" $
            decide (ctxAt (Epoch 0)) (RegisterActor alice "  " Owner) (emptyRegistry org)
                `shouldRejectWith` EmptyActorName

        it "AU5 ApprovalRequired では、Owner の承認がなければ登録できない" $
            withRegistry required $ \reg -> do
                decide (ctxAt e5) (RegisterActor carol "Carol" Member) reg `shouldRejectWith` ApprovalMissing
                decide (approvedBy reg bob 2 (ctxAt e5)) (RegisterActor carol "Carol" Member) reg
                    `shouldRejectWith` ApproverNotPermitted bob
                shouldAccept (decide (approvedBy reg alice 1 (ctxAt e5)) (RegisterActor carol "Carol" Member) reg)

        it "AU8 停止した利用者を再び停止できず、役割も変えられない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                decide (ctxAt e5) (RetireActor bob (reason "退職")) reg `shouldRejectWith` AlreadyRetired bob
                decide (ctxAt e5) (ChangeActorRole bob Owner) reg `shouldRejectWith` RetiredActor bob

        it "未登録の利用者の役割は変えられない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (ChangeActorRole carol Owner) reg `shouldRejectWith` UnknownActor carol

        it "停止は理由とともに残り、過去の Epoch では有効なまま" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                (fmap fst . actorRetirement =<< findActor bob reg) `shouldBe` Just e5
                (isActorActiveAt e4 <$> findActor bob reg) `shouldBe` Just True
                (isActorActiveAt e5 <$> findActor bob reg) `shouldBe` Just False

    describe "方針と最後の Owner（AU1・AU2、FR-ACT-005）" $ do
        it "AU1 パスキーを持つ Owner がいなければ ApprovalRequired にできない" $ do
            let
                noKey = runAll [(plain, RegisterActor alice "Alice" Owner)]
            withRegistry noKey $ \reg ->
                decide (ctxAt (Epoch 1)) (ChangeApprovalPolicy ApprovalRequired) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU1 ApprovalOptional で最後の Owner の最後のパスキーを止めた後は、ApprovalRequired にできない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential alice (credOf 1) (reason "紛失"))) $ \reg -> do
                hasCredentialedOwnerAt e5 reg `shouldBe` False
                decide (approvedBy reg bob 2 (ctxAt e5)) (ChangeApprovalPolicy ApprovalRequired) reg
                    `shouldRejectWith` LastOwnerCredential
                decide (ctxAt e5) (ChangeApprovalPolicy ApprovalRequired) reg `shouldRejectWith` LastOwnerCredential
                policyAt e5 reg `shouldBe` ApprovalOptional

        it "AU1 パスキーを持つ Owner がいれば ApprovalRequired にできる" $
            withRegistry required $ \reg ->
                policyAt e5 reg `shouldBe` ApprovalRequired

        it "AU2 ApprovalRequired の間、最後の Owner の最後のパスキーを停止できない" $
            withRegistry required $ \reg ->
                decide (approvedBy reg alice 1 (ctxAt e5)) (RevokeCredential alice (credOf 1) (reason "紛失")) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU2 ApprovalRequired の間、最後の Owner を停止・降格できない" $
            withRegistry required $ \reg -> do
                decide (approvedBy reg alice 1 (ctxAt e5)) (RetireActor alice (reason "退職")) reg
                    `shouldRejectWith` LastOwnerCredential
                decide (approvedBy reg alice 1 (ctxAt e5)) (ChangeActorRole alice Member) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU2 パスキーを持つ Owner が別にいれば、Owner を降格できる" $
            withRegistry required $ \reg -> do
                let
                    promote = run (approvedBy reg alice 1 (ctxAt e5)) (ChangeActorRole bob Owner) reg
                withRegistry promote $ \reg' ->
                    shouldAccept
                        (decide (approvedBy reg' alice 1 (ctxAt (Epoch 6))) (ChangeActorRole alice Member) reg')

        it "FR-ACT-002 ApprovalOptional では最後のパスキーも停止できる" $
            withRegistry seeded $ \reg ->
                shouldAccept (decide (ctxAt e4) (RevokeCredential alice (credOf 1) (reason "紛失")) reg)

        it "AU8 停止したパスキーは再び停止できず、同じ credential を足し直せない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                decide (ctxAt e5) (RevokeCredential bob (credOf 2) (reason "紛失")) reg
                    `shouldRejectWith` AlreadyRevoked (credOf 2)
                decide (withProof 2 (ctxAt e5)) (AddCredential bob (newCred 2)) reg
                    `shouldRejectWith` CredentialAlreadyRegistered (credOf 2)

        it "他の利用者のパスキーを、その利用者のものとして停止できない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (RevokeCredential alice (credOf 2) (reason "紛失")) reg
                    `shouldRejectWith` UnknownCredential (credOf 2)

        it "AU2 性質：ApprovalRequired の下で受け付けた操作の後も、パスキーを持つ Owner が残る" $
            withNumTests 300 . checkCoverage $
                forAll (listOf1 (elements administration)) $ \ops ->
                    let
                        (_, _, accepted, rejected, held) = foldl' walk (e5, requiredOrEmpty, 0 :: Int, 0 :: Int, True) ops
                    in
                        cover 50 (accepted > 0) "受け付けた操作がある"
                            . cover 50 (rejected > 0) "拒否した操作がある"
                            $ held
    where
        requiredOrEmpty = either (const (emptyRegistry org)) id required
        administration =
            [ RevokeCredential alice (credOf 1) (reason "紛失")
            , RetireActor alice (reason "退職")
            , ChangeActorRole alice Member
            , ChangeActorRole bob Owner
            , RevokeCredential bob (credOf 2) (reason "紛失")
            , RetireActor bob (reason "退職")
            , ChangeApprovalPolicy ApprovalOptional
            , ChangeApprovalPolicy ApprovalRequired
            ]
        approverOf reg e =
            case [ a
                 | a <- [alice, bob]
                 , isRight (verifyApproval reg e (txDigest e) a (assertion org (credNo a) (txDigest e)))
                 ] of
                a : _ -> a
                [] -> alice
        credNo a = if a == alice then 1 else 2
        applyOp (e, reg) cmd =
            let
                a = approverOf reg e
            in
                (nextEpoch e,) <$> run (approvedBy reg a (credNo a) (ctxAt e)) cmd reg
        walk (e, reg, accepted, rejected, held) cmd = case applyOp (e, reg) cmd of
            Right (e', reg') ->
                ( e'
                , reg'
                , accepted + 1
                , rejected
                , held && (policyAt e' reg' == ApprovalOptional || hasCredentialedOwnerAt e' reg')
                )
            Left _ -> (e, reg, accepted, rejected + 1, held)
