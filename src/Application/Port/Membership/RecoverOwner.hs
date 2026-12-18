-- | Organization Root 鍵による Owner の復旧（9.8.5）：リクエストとレスポンス（Port）。
module Application.Port.Membership.RecoverOwner
    ( RecoverOwnerRequest (..)
    , RecoverOwnerResponse (..)
    )
where

import Data.ByteString (ByteString)

import Domain.Membership (MemberExchangeKey, MemberSigningKey, PeerId)
import Domain.Shared.Epoch (Epoch)


data RecoverOwnerRequest = RecoverOwnerRequest {
    recoverPeer :: PeerId
    , recoverSigningKey :: MemberSigningKey
    , recoverExchangeKey :: MemberExchangeKey
    , recoverSignature :: ByteString
    }
    deriving stock (Eq, Show)


newtype RecoverOwnerResponse = RecoverOwnerResponse {responseEpoch :: Epoch}
    deriving stock (Eq, Show)
