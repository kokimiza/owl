module Interface.Presenter.Actor.SubjectSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Domain.Actor
    ( ActorClaim (..)
    , ActorEvent (..)
    , ActorId
    , ActorRole (Owner)
    , PasskeyEvidence (..)
    )
import Domain.Book (applyEvent, emptyBookState)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (Actor (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Actor.Subject (subjectText)
import Query.ActorView (subjectView)
import Support.Fixtures (assured, mkId)
import Support.PasskeyFixture (testCredentialId)


spec :: Spec
spec = describe "AC-101 FR-ACT-003 AU6 記録の主体の表示" do
    it "名乗り・登録・サインイン・承認の 4 段を、文字で区別して示す" do
        let
            shown lang = map (subjectText lang . subjectView state . User) claims
        length (nubOrd (shown Japanese)) `shouldBe` 4
        length (nubOrd (shown English)) `shouldBe` 4
    it "登録した利用者を、識別子ではなく登録簿の表示名で示す" do
        traverse_
            (\claim -> subjectText Japanese (subjectView state (User claim)) `shouldSatisfy` T.isPrefixOf "Alice")
            (drop 1 claims)
    it "利用者以外の主体には、本人確認の段を付けない" $
        subjectText Japanese (subjectView state (System "owl-merge/1")) `shouldBe` "owl-merge/1"
    it "登録簿にない利用者は、短縮 ID で示し、登録済みの名前と取り違えない" $
        subjectText Japanese (subjectView state (User (Registered (mkId 99))))
            `shouldNotSatisfy` T.isInfixOf "Alice"
    where
        alice :: ActorId
        alice = mkId 41
        state =
            foldl'
                applyEvent
                emptyBookState
                [ MembershipEvent
                    ( OrganizationCreated
                        (mkId 40)
                        (assured (mkOrganizationRootKey (BS.replicate 32 7)))
                        (mkId 43)
                        (assured (mkMemberSigningKey (BS.replicate 32 8)))
                        (assured (mkMemberExchangeKey (BS.replicate 32 9)))
                    )
                , ActorEvent (ActorRegistered alice "Alice" Owner)
                ]
        claims =
            [ Declared "Alice"
            , Registered alice
            , SignedIn alice (mkId 42)
            , Approved alice (PasskeyEvidence testCredentialId mempty mempty mempty)
            ]
