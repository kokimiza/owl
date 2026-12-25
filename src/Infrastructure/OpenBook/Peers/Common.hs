-- | 端末の操作に共通の失敗と、構成員の読み方。
module Infrastructure.OpenBook.Peers.Common
    ( PeerError (..)
    , membershipOf
    , ensureOrganization
    , parsePeerAddress
    , peerMembers
    , useCase
    )
where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)

import Application.Command.Env (CommandEnv, Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.Membership.CreateOrganization (createOrganization)
import Domain.Book (BookError (..), BookState, bookMembership)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Infrastructure.Ipc.Message (Address, parseAddress)
import Infrastructure.OpenBook.Session


-- | 端末の操作の失敗。表示文面はプレゼンテーション層が決める。
data PeerError
    = PeerNoBook
    | PeerNoOrganization
    | PeerBookMismatch
    | PeerAlreadyJoined
    | PeerFailure Failure
    | PeerStore StoreError
    | PeerPairingFailed
    | PeerInviteExpired
    | PeerRecoveryCodeMismatch
    | PeerKeyUnavailable
    | -- | この端末が組織の現在の構成員でない（構成員の一覧に署名できない）
      PeerInviterNotMember
    deriving stock (Eq, Show)


membershipOf :: OpenBook -> MembershipState
membershipOf = bookMembership . openedState


-- | 組織がなければ、Root 鍵を持つこの端末を最初の Owner として組織を作る。
ensureOrganization :: OpenBook -> IO (Either PeerError OpenBook)
ensureOrganization session
    | isNothing (openedRepository session) = pure (Left PeerNoBook)
    | isJust (membershipOrganization (membershipOf session)) = pure (Right session)
    | otherwise =
        runUseCase session createOrganization >>= \case
            Right (session', _) -> pure (Right session')
            Left (Refused (Rejected [FounderUnavailable])) -> pure (Left PeerNoOrganization)
            Left failure -> pure (Left (PeerFailure failure))


{- | すべての登録期間（失効済みを含む）と現在の Epoch。
| アドレス（ホスト:ポート）を読む。
-}
parsePeerAddress :: Text -> Maybe Address
parsePeerAddress = parseAddress


peerMembers :: OpenBook -> (Maybe OrganizationId, Epoch, [Member])
peerMembers session =
    ( membershipOrganization membership
    , membershipEpoch membership
    , findAllMembers membership
    )
    where
        membership = membershipOf session


-- | ユースケースを実行し、失敗を 'PeerError' に寄せる。
useCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either PeerError (OpenBook, r))
useCase session action =
    runUseCase session action >>= \case
        Right done -> pure (Right done)
        Left failure -> pure (Left (PeerFailure failure))
