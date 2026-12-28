-- | 端末の参加（ペアリング）と、鍵を配る相手・包んだ相手の判断（9.8.3・9.10.3）。
module Domain.Membership.Pairing
    ( PairingFailure (..)
    , isCountedFailure
    , invitationLifetime
    , joinedMembershipLifetime
    , provisionalMembership
    , findVouchingInviter
    , nextDataKeyVersion
    , keyRecipients
    , revokedByRecovery
    , findKeyWrapper
    , findTrustedWrapper
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Time.Clock (NominalDiffTime)
import Data.Word (Word32)

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.State
import Domain.Shared.Epoch (Epoch (..))


-- | 参加の失敗の理由。相手と利用者には区別を見せない（端末のログにだけ残す）。
data PairingFailure
    = -- | 参加の要求が読めない
      MalformedPairRequest
    | -- | 要求の招待がこの招待と違う
      InviteMismatch
    | -- | 要求の端末が接続で証明した端末と違う
      PeerMismatch
    | -- | 招待コードによる HMAC が合わない（コードの誤り・この接続のものでない）
      HmacMismatch
    | -- | 名乗った署名公開鍵の秘密鍵を持つことの署名が合わない
      PossessionMismatch
    | -- | 利用者が指紋を承認しなかった
      FingerprintDeclined
    | -- | 帳簿が端末の登録を拒否した
      RegistrationRefused
    | -- | 登録した端末へ渡す鍵と一覧を用意できなかった
      ResponseUnprepared
    deriving stock (Bounded, Enum, Eq, Show)


{- | 招待コードを当てようとした試行として数える失敗か。続けば招待を無効にする。
利用者が断ったこと・こちらの都合の失敗は、相手の試行ではないので数えない。
-}
isCountedFailure :: PairingFailure -> Bool
isCountedFailure = \case
    MalformedPairRequest -> True
    InviteMismatch -> True
    PeerMismatch -> True
    HmacMismatch -> True
    PossessionMismatch -> True
    FingerprintDeclined -> False
    RegistrationRefused -> False
    ResponseUnprepared -> False


-- | 発行する招待の期限。その場で参加する手順なので短くする。
invitationLifetime :: NominalDiffTime
invitationLifetime = 15 * 60


-- | 参加した端末が、帳簿の複製が自分の登録に追いつくまで、構成員の一覧を認証の根拠にできる期間。
joinedMembershipLifetime :: NominalDiffTime
joinedMembershipLifetime = 7 * 24 * 60 * 60


{- | 構成員の一覧だけから作る Membership。Root 鍵の署名は確かめられないので、
包んだ端末の権限と署名・参加した端末の登録の確認にだけ使う。
-}
provisionalMembership :: OrganizationId -> [Member] -> Maybe MembershipState
provisionalMembership org members =
    (\root -> membershipFromSegments org root latest 1 members)
        <$> mkOrganizationRootKey (BS.replicate 32 0)
    where
        latest = foldl' max (Epoch 1) (map memberGrantedAt members)


{- | 渡された一覧を、参加する端末が信じてよいときの、招待した端末。

一覧の中で、名乗る Epoch に登録され、いま構成員を管理でき、参加する端末も登録されていること。
一覧の署名がその端末のものかは、呼び出し側が確かめる。
-}
findVouchingInviter
    :: PeerId
    -- ^ 招待した端末
    -> Epoch
    -- ^ 一覧が書く、その端末の登録の Epoch
    -> PeerId
    -- ^ 参加する端末
    -> MembershipState
    -> Maybe Member
findVouchingInviter inviter granted joining membership = do
    member <- currentMember inviter membership
    guard (memberGrantedAt member == granted)
    guard (hasPermissionAt inviter ManageMembership (membershipEpoch membership) membership)
    guard (isJust (currentMember joining membership))
    pure member


-- | 次に記録するデータ暗号化鍵の版。
nextDataKeyVersion :: MembershipState -> Word32
nextDataKeyVersion membership = membershipDataKeyVersion membership + 1


-- | 鍵を包んで渡す相手：配る端末自身を除く、失効していない構成員。
keyRecipients :: PeerId -> MembershipState -> [Member]
keyRecipients = otherActiveMembers


-- | 復旧で失効する端末：新しい Owner になる端末を除く、失効していないすべての構成員（6.22.1）。
revokedByRecovery :: PeerId -> MembershipState -> [Member]
revokedByRecovery = otherActiveMembers


otherActiveMembers :: PeerId -> MembershipState -> [Member]
otherActiveMembers self membership =
    [ member
    | member <- findAllMembers membership
    , isNothing (memberRevokedAt member)
    , memberPeer member /= self
    ]


{- | 鍵を包んだ端末。その Epoch に構成員を管理できたときだけ認める。
まだ届いていない Epoch かどうかは見ない（同期で受け取るときに 'Domain.Book.AuthoredTx.judgeAuthor' が待たせる）。
-}
findKeyWrapper :: PeerId -> Epoch -> MembershipState -> Maybe Member
findKeyWrapper wrapper epoch membership = do
    guard (hasPermissionAt wrapper ManageMembership epoch membership)
    validAt wrapper epoch membership


{- | 同期で届いた鍵を取り込んでよいとき、それを包んだ端末：いま構成員を管理できる端末で、記録済みの版だけ。
失効した端末が、まだ記録のない版の鍵を先に入れさせることを防ぐ。

役割を下げられても構成員のままの端末からは、自分の記録で進めた版（@renewals@）だけを受け取る。受け取らないと、その端末が
並行して書いた失効の後、だれも新しい鍵を持てない。構成員なので、その鍵を知っていてもよい。
-}
findTrustedWrapper
    :: Set (PeerId, Word32) -> PeerId -> Epoch -> Word32 -> MembershipState -> Maybe Member
findTrustedWrapper renewals wrapper epoch version membership = do
    guard (version <= membershipDataKeyVersion membership)
    managing <|> renewing
    where
        managing = do
            guard (hasPermissionAt wrapper ManageMembership (membershipEpoch membership) membership)
            findKeyWrapper wrapper epoch membership
        renewing = do
            guard ((wrapper, version) `Set.member` renewals)
            currentMember wrapper membership
