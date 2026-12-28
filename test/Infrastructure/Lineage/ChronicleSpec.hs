-- | 開いた記録から、画面が読む状態と履歴を作る（packages/eyrie/docs/design/08-owl.md 8.11）。
module Infrastructure.Lineage.ChronicleSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Eyrie (localStore)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor.Approval (ActorClaim (Approved), ClaimStrength (..), claimStrength)
import Domain.Actor.Registry (ActorEvent (..), NewCredential (..))
import Domain.Authority.Key (VerifyingKey (..))
import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..))
import Domain.Shared.Actor (Actor (..), claimedActor, declaredUser)
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Lineage.Chronicle
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Signing (passkeySigner)
import Support.AppFixtures
import Support.Fixtures
import Support.Lineage
import Support.PasskeyFixture
import Support.Personnel (alice, bob)

import Domain.Actor.Registry qualified as Person


spec :: Spec
spec = describe "Infrastructure.Lineage.Chronicle" do
    it "UC-001 UC-003 読んだ状態と履歴は、記録したイベントを、今の状態に当てたものと同じになる" $ making \made -> do
        first' <- readBook (desk made) (held made) >>= expectRight "読む"
        committed <- expectCommitted (recordTransaction (envOn 2) (chronicled first') purchase)
        events <- expectJust "イベント" (nonEmpty (toList (committedEvents committed)))
        written <-
            recordIn (desk made) (localStore (folder made)) (held made) (saying events) >>= expectRight "記録"
        second <- readBook (desk made) written >>= expectRight "読む"
        let
            headers = map fst (transcript second)
        map snd (transcript first') `shouldBe` [toList (createdEvents made)]
        map snd (transcript second) `shouldBe` [toList (createdEvents made), toList events]
        -- 端末と利用者も、記録の並びも入っている
        latest <- lastOf "記録" headers
        noteTransaction (foldl' applyEvent (chronicled first') events) (latest, [])
            `shouldBe` chronicled second
        map txActor headers `shouldBe` [declaredUser "owner", declaredUser "owner"]
        map txRecordedAt headers `shouldBe` map envRecordedAt [envOn 1, envOn 2]
        [txLink h | h <- headers] `shouldBe` (Genesis : [Follows (txId h) | h <- take 1 headers])
        toList (writtenBy second) `shouldBe` [dummyPeer, dummyPeer]
        Map.keys (writtenBy second) `shouldMatchList` map txId headers

    it "UC-003 書いた一件だけを足しても、初めから読み直したものと同じになる" $ making \made -> do
        first' <- readBook (desk made) (held made) >>= expectRight "読む"
        let
            writing (earlier, book) events = do
                next <- recordIn (desk made) (localStore (folder made)) book (saying events) >>= expectRight "記録"
                shown <- readOn (desk made) earlier next >>= expectRight "続き"
                again <- readBook (desk made) next >>= expectRight "読み直し"
                shown `shouldBe` again
                length (transcript shown) `shouldBe` length (transcript earlier) + 1
                pure (shown, next)
            bought seed (earlier, book) = do
                done <- expectCommitted (recordTransaction (envOn seed) (chronicled earlier) purchase)
                expectJust "イベント" (nonEmpty (toList (committedEvents done))) >>= writing (earlier, book)
        _ <-
            bought 2 (first', held made)
                >>= bought 3
                -- 端末と利用者の記録も、同じように足せる
                >>= \so ->
                    writing so (MembershipEvent (DataKeyRotated 2) :| [])
                        >>= bought 4
        pure ()

    it "UC-003 二件以上進んでいれば、足さずに読み直す" $ making \made -> do
        first' <- readBook (desk made) (held made) >>= expectRight "読む"
        (_, further) <- purchasing made 2
        shown <- readOn (desk made) first' further >>= expectRight "続き"
        again <- readBook (desk made) further >>= expectRight "読み直し"
        length (transcript shown) `shouldBe` 3
        shown `shouldBe` again

    it "FR-ACT-005 本人確認の段と、記録した端末を、使った権限から示す" $ making \made -> do
        nextCode <- newRecoveryCode
        nextKey <- newRecoveryKey
        let
            enrolling =
                ActorEvent (ActorRegistered alice "山田" Person.Owner)
                    :| [ActorEvent (CredentialAdded alice (NewCredential testCredentialId testPublicKey "鍵"))]
            signing = \case
                PasskeyVerifier _ -> Just (passkeySigner (fmap Right . answerTo (organization made) testScalar))
                _ -> Nothing
            say events book =
                recordIn (desk made) (localStore (folder made)) book events {signerFor = signing}
                    >>= expectRight "記録"
        evidence <- answerTo (organization made) testScalar "下書き"
        book <-
            say (saying enrolling) {through = Recovering (recovery made) nextCode nextKey} (held made)
                >>= say
                    (saying (ActorEvent (ActorRegistered bob "佐藤" Person.Member) :| [])) {
                        actingAs = User (Approved alice evidence)
                        }
        told <- readBook (desk made) book >>= expectRight "読む"
        let
            headers = map fst (transcript told)
            known (User claim) = claimStrength claim
            known _ = DeclaredClaim
        map (claimedActor . txActor) headers `shouldBe` [Nothing, Nothing, Just alice]
        map (known . txActor) headers `shouldBe` [DeclaredClaim, DeclaredClaim, ApprovedClaim]
        -- 復旧の鍵で書いた記録には、端末が書かれていない
        [Map.lookup (txId h) (writtenBy told) | h <- headers]
            `shouldBe` [Just dummyPeer, Nothing, Just dummyPeer]
        -- 利用者も、画面用の状態に入っている
        fmap (map Person.actorName . Person.findAllActors) (bookActors (chronicled told))
            `shouldBe` Just ["山田", "佐藤"]
