-- | Organization Root 鍵による Owner の復旧（9.8.5）：リクエストとレスポンス（Port）。
module Application.Port.Membership.RecoverOwner
    ( RecoverOwnerRequest (..)
    , RecoverOwnerResponse (..)
    )
where

import Data.ByteString (ByteString)

import Domain.Actor (ActorId, NewCredential)
import Domain.Membership (MemberExchangeKey, MemberSigningKey, PeerId)
import Domain.Shared.Epoch (Epoch)


data RecoverOwnerRequest = RecoverOwnerRequest {
    recoverPeer :: PeerId
    , recoverSigningKey :: MemberSigningKey
    , recoverExchangeKey :: MemberExchangeKey
    , recoverSignature :: ByteString
    -- ^ Organization Root 鍵の署名
    , recoverPasskey :: Maybe (ActorId, NewCredential)
    -- ^ 登録を初期化する利用者（Owner）と、新しいパスキー（AU7）
    }
    deriving stock (Eq, Show)


newtype RecoverOwnerResponse = RecoverOwnerResponse {responseEpoch :: Epoch}
    deriving stock (Eq, Show)
