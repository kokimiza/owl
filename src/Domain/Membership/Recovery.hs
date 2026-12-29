-- | Organization Root 鍵による復旧の署名の検証。
module Domain.Membership.Recovery
    ( ownerRecoveryMessage
    , verifyOwnerRecovery
    , verifyRecovery
    , verifyRecoveryWith
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed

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


{- | 状態の組織・Epoch に対して Owner 復旧の署名を確かめる（再生時の検証にも使う）。

記録に書かれた復旧の鍵が、状態の組織の鍵と一致することも求める。記録のある帳簿では
復旧の鍵は使うたびに替わるので、一致の確認は step が、使った主体の鍵と比べる。
-}
verifyOwnerRecovery
    :: MembershipState
    -> PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> OrganizationRootKey
    -> ByteString
    -> Bool
verifyOwnerRecovery state peer signing exchange root signature =
    maybe
        False
        ( \org ->
            root == organizationRoot org
                && verifyRecoveryWith root (organizationId org) (organizationEpoch org) peer signing exchange signature
        )
        (membershipOrg state)


verifyRecovery
    :: Organization -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyRecovery org =
    verifyRecoveryWith (organizationRoot org) (organizationId org) (organizationEpoch org)


-- | 指定した復旧の鍵で、Owner 復旧の署名を確かめる。
verifyRecoveryWith
    :: OrganizationRootKey
    -> OrganizationId
    -> Epoch
    -> PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> ByteString
    -> Bool
verifyRecoveryWith root org epoch peer signing exchange signature =
    case ( Ed.publicKey (organizationRootKeyBytes root)
         , Ed.signature signature
         ) of
        (CryptoPassed public, CryptoPassed proof) ->
            Ed.verify public (ownerRecoveryMessage org epoch peer signing exchange) proof
        _ -> False
