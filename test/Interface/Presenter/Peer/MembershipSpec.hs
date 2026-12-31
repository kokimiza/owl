-- | 端末の一覧と失敗の表示（設計書 6.22・11.6）。失効済みを現役として見せない。
module Interface.Presenter.Peer.MembershipSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), displayId)
import Infrastructure.OpenBook (PeerError (..), RevocationReview (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Peer.Membership
import Query.ActorView (InvitationProgress (..), InvitationView (..))
import Support.Fixtures (assured)


spec :: Spec
spec = do
    it "端末失効後は未使用かつ有効な招待だけを示し、取り消しを勧める" do
        let
            invitation name = InvitationView (Id own) name (UTCTime (fromGregorian 2030 1 1) 0)
            stopped = [invitation "Bob" InvitationInactive, invitation "Eve" Used, invitation "Tom" Lapsed]
            review = RevocationReview [] [] [] [] Nothing
            render lang views = T.unlines (noticeLines (outcomeNotice (presentRevoked lang (Id other) (Epoch 3) views review)))
        for_ [Japanese, English] \lang -> do
            render lang stopped `shouldSatisfy` (not . T.isInfixOf "owl actor withdraw")
            let
                message = render lang (invitation "Alice" AwaitingUse : stopped)
            for_ ["Alice", "owl actor withdraw"] \name -> message `shouldSatisfy` T.isInfixOf name
            for_ ["Bob", "Eve", "Tom"] \name -> message `shouldSatisfy` (not . T.isInfixOf name)
    describe "端末の一覧" do
        it "FR-MEM-003 失効済みは失効として示し、現役と混ぜない" do
            let
                outcome = presentMembers Japanese own (Just org) (Epoch 3) members
                lines' = noticeLines (outcomeNotice outcome)
            outcomeExit outcome `shouldBe` 0
            noticeTone (outcomeNotice outcome) `shouldBe` Succeeded
            case lines' of
                [_heading, selfLine, revokedLine] -> do
                    T.unpack selfLine `shouldContain` "この端末"
                    T.unpack revokedLine `shouldContain` "失効"
                    T.unpack revokedLine `shouldNotContain` "有効"
                unexpected -> expectationFailure ("unexpected lines: " <> show unexpected)
        it "英語でも役割と状態を示す" do
            let
                lines' =
                    noticeLines (outcomeNotice (presentMembers English own (Just org) (Epoch 3) members))
            case lines' of
                [_heading, selfLine, revokedLine] -> do
                    T.unpack selfLine `shouldContain` "owner"
                    T.unpack revokedLine `shouldContain` "revoked"
                unexpected -> expectationFailure ("unexpected lines: " <> show unexpected)
    describe "復旧の前に示すこと（9.8.5）" do
        let
            shown revoked newest = T.unpack (T.unlines (recoveryPlan Japanese own revoked newest))
        it "FR-MEM-003 失効する端末・届いていない記録の扱い・最後の記録の日時・招待が先であることを示す" do
            let
                plan = shown members (Just (UTCTime (fromGregorian 2027 3 1) 0))
            for_ members \m -> plan `shouldContain` T.unpack (displayId (memberPeer m))
            plan `shouldContain` "2027-03-01"
            plan `shouldContain` "owl peer invite"
            plan `shouldContain` "受け入れられなくなります"
        it "失効する端末がなければ、ないと示す" do
            shown [] Nothing `shouldContain` "失効する端末はありません"
    describe "失敗" do
        it "失敗ごとに違う文面と終了コードを返す" do
            let
                errors =
                    [ PeerNoBook
                    , PeerNoOrganization
                    , PeerBookMismatch
                    , PeerAlreadyJoined
                    , PeerPairingFailed
                    , PeerInviteExpired
                    , PeerRecoveryCodeMismatch
                    , PeerKeyUnavailable
                    , PeerInviterNotMember
                    ]
                outcomes = map (presentPeerError Japanese) errors
            map outcomeExit outcomes `shouldBe` [4, 1, 1, 1, 4, 1, 1, 4, 1]
            length
                ( foldr
                    (\o acc -> if o `elem` acc then acc else o : acc)
                    []
                    (map (noticeLines . outcomeNotice) outcomes)
                )
                `shouldBe` length errors
            map (noticeTone . outcomeNotice) outcomes `shouldBe` replicate (length errors) Failed


own :: UUID
own = UUID.fromWords64 0x0196000000007000 0x8000000000000001


other :: UUID
other = UUID.fromWords64 0x0196000000007000 0x8000000000000002


org :: OrganizationId
org = Id (UUID.fromWords64 0x0196000000007000 0x8000000000000006)


key :: Int -> MemberSigningKey
key n = assured (mkMemberSigningKey (BS.replicate 32 (fromIntegral n)))


exchangeKey :: Int -> MemberExchangeKey
exchangeKey n = assured (mkMemberExchangeKey (BS.replicate 32 (fromIntegral n)))


members :: [Member]
members =
    [ mkMemberSegment (Id own) (key 1) (exchangeKey 1) Owner (Epoch 1) Nothing
    , mkMemberSegment (Id other) (key 2) (exchangeKey 2) Bookkeeper (Epoch 2) (Just (Epoch 3))
    ]
