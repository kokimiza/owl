{-# LANGUAGE DefaultSignatures #-}

-- | 承認と所有の証明の対象のダイジェスト（設計書 6.25.4）。
module Infrastructure.Codec.Digest
    ( approvalDigest
    , proofDigest
    , withoutApproval
    )
where

import Data.Aeson (Value (..))
import Data.Foldable (toList)

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS

import Domain.Shared.Digest (Digest, HashPurpose (..), sha256)
import Infrastructure.Codec.Json


{- | 承認のチャレンジ（6.25.2）：@actor.approval@（証拠）を除き、Actor ID を含む
正規化した Tx 全体の SHA-256。承認を別の Tx に移せない。
-}
approvalDigest :: Value -> Digest 'ApprovalPurpose
approvalDigest body =
    sha256 ("owl/actor-approval/1" <> LBS.toStrict (canonicalJson (withoutApproval body)))


{- | 所有の証明のチャレンジ（6.25.2）：@actor.approval@ と @credentialProofs@ を除いた
正規化した Tx 全体の SHA-256。
-}
proofDigest :: Value -> Digest 'CredentialProofPurpose
proofDigest body =
    sha256 ("owl/credential-proof/1" <> LBS.toStrict (canonicalJson (withoutProofs body)))
    where
        withoutProofs = \case
            Object fields ->
                withoutApproval (Object (KeyMap.delete "credentialProofs" fields))
            other -> withoutApproval other


{- | 主体の承認の証拠だけを取り除く（Actor ID は残す）。

登録・サインイン・承認の主体は、段によらず Actor ID だけにそろえる。
承認の対象は「誰が承認するか」で決まり、段の表し方では変わらない。
-}
withoutApproval :: Value -> Value
withoutApproval = \case
    Object fields ->
        Object
            ( case KeyMap.lookup "actor" fields of
                Just actor -> KeyMap.insert "actor" (stripEvidence actor) fields
                Nothing -> fields
            )
    other -> other
    where
        stripEvidence = \case
            Object actor
                | Just (Object claim) <- KeyMap.lookup "contents" actor
                , Just (String tag) <- KeyMap.lookup "tag" claim
                , tag `elem` ["Registered", "SignedIn", "Approved"]
                , Just contents <- KeyMap.lookup "contents" claim ->
                    Object
                        ( KeyMap.insert
                            "contents"
                            ( case contents of
                                Array parts
                                    | actorId : _ <- toList parts -> actorId
                                other -> other
                            )
                            actor
                        )
            other -> other
