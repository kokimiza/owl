-- | Organization Root 鍵による復旧の署名の検証。
module Domain.Membership.Recovery
    ( ownerRecoveryMessage
    , verifyOwnerRecovery
    , verifyRecovery
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Membership.Key
import Domain.Membership.State
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))


-- | Owner の復旧で Organization Root 鍵が署名する内容（組織・端末・鍵・現在の Epoch）。
ownerRecoveryMessage
    :: OrganizationId -> Epoch -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString
ownerRecoveryMessage (Id org) (Epoch epoch) (Id peer) signing exchange =
    BS.concat
        [ "owl/owner-recovery/1"
        , uuidBytes org
        , epochBytes
        , uuidBytes peer
        , memberSigningKeyBytes signing
        , memberExchangeKeyBytes exchange
        ]
    where
        uuidBytes = LBS.toStrict . UUID.toByteString
        epochBytes = BS.pack [fromIntegral (epoch `div` (256 ^ n)) | n <- [7, 6 .. 0 :: Int]]


-- | 状態の組織・Epoch に対して Owner 復旧の署名を確かめる（再生時の検証にも使う）。
verifyOwnerRecovery
    :: MembershipState -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyOwnerRecovery state peer signing exchange signature =
    maybe False (\org -> verifyRecovery org peer signing exchange signature) (membershipOrg state)


verifyRecovery
    :: Organization -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyRecovery org peer signing exchange signature =
    case ( Ed.publicKey (organizationRootKeyBytes (organizationRoot org))
         , Ed.signature signature
         ) of
        (CryptoPassed public, CryptoPassed proof) ->
            Ed.verify
                public
                ( ownerRecoveryMessage
                    (organizationId org)
                    (organizationEpoch org)
                    peer
                    signing
                    exchange
                )
                proof
        _ -> False
