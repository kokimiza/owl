module Query.ActorViewSpec (spec) where

import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor hiding (applyEvent)
import Domain.Book.State (applyEvent, emptyBookState, recordTransaction)
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (declaredUser)
import Query.ActorView (findActiveCredential)
import Support.Fixtures (assured, mkId, reason)
import Support.PasskeyFixture (testPublicKey)


spec :: Spec
spec = describe "FR-ACT-002 findActiveCredential：名前で指すパスキー" do
    it "同じ利用者の有効なパスキーを、付けた名前で見つける" $
        findActiveCredential (stateAfter [phone 1]) alice "phone" `shouldBe` Just (key 1)
    it "同じ名前のパスキーが二つあれば、取り違えないよう選ばない" $
        findActiveCredential (stateAfter [phone 1, phone 2]) alice "phone" `shouldBe` Nothing
    it "失効したものは数えず、残った一つを選ぶ" $
        findActiveCredential
            (stateAfter [phone 1, phone 2, CredentialRevoked alice (key 1) lost])
            alice
            "phone"
            `shouldBe` Just (key 2)
    it "ほかの利用者のパスキーは見つけない" $
        findActiveCredential (stateAfter [phone 1]) bob "phone" `shouldBe` Nothing
    where
        alice, bob :: ActorId
        alice = mkId 41
        bob = mkId 44
        key n = assured (mkCredentialId (BS.replicate 32 n))
        phone n = CredentialAdded alice (NewCredential (key n) testPublicKey "phone")
        lost = reason "紛失"
        -- 利用者の変更は、記録した Tx の次の Epoch から効く
        stateAfter events =
            recordTransaction header . foldl' applyEvent emptyBookState $
                MembershipEvent
                    ( OrganizationCreated
                        (mkId 40)
                        (assured (mkOrganizationRootKey (BS.replicate 32 7)))
                        (mkId 43)
                        (assured (mkMemberSigningKey (BS.replicate 32 8)))
                        (assured (mkMemberExchangeKey (BS.replicate 32 9)))
                    )
                    : map ActorEvent ([ActorRegistered alice "Alice" Owner, ActorRegistered bob "Bob" Owner] <> events)
        header =
            TxHeader {
                txBook = mkId 900
                , txId = mkId 1000
                , txLink = Genesis
                , txActor = declaredUser "owner"
                , txRecordedAt = read "2026-01-05 00:00:00 UTC"
                }
