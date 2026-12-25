-- | 識別子の供給・端末・実行文脈（設計書 10.3）。
module Support.AppFixtures.Env
    ( supplyFrom
    , at
    , dummyPeer
    , dummyFounder
    , envOn
    , expectCommitted
    , firstOf
    , expectResolved
    , isRejected
    , requestErrors
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (minutesToTimeZone)
import Data.Word (Word64)

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Resolve.Error (RequestError)
import Domain.Membership
    ( OrganizationFounder (..)
    , PeerId
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))


-- | 区別できる UUID を返す識別子の供給。@seed@ ごとに上位だけが異なる。
supplyFrom :: Word64 -> IdSupply
supplyFrom seed =
    mkIdSupply
        (\n -> UUID.fromWords64 (0x0196000000007000 + seed) (0x8000000000000000 + fromIntegral n))


at :: Day -> UTCTime
at d = UTCTime d 0


-- | テスト用の端末と、組織を作る端末の公開鍵（実鍵ではない）。
dummyPeer :: PeerId
dummyPeer = Id (UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f) -- Support.Store.testPeer と同じ端末


-- | 種 3（Root）・1（署名）・2（鍵交換）から導いた実鍵。復旧の署名も確かめられる。
dummyFounder :: OrganizationFounder
dummyFounder =
    OrganizationFounder
        dummyPeer
        (fromMaybe (error "fixture root key") (mkOrganizationRootKey (edPublic 3)))
        (fromMaybe (error "fixture signing key") (mkMemberSigningKey (edPublic 1)))
        (fromMaybe (error "fixture exchange key") (mkMemberExchangeKey (xPublic 2)))
    where
        edPublic n = case Ed.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (Ed.toPublic secret)
            CryptoFailed _ -> error "fixture key"
        xPublic n = case X25519.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (X25519.toPublic secret)
            CryptoFailed _ -> error "fixture key"


envOn :: Word64 -> CommandEnv
envOn seed =
    CommandEnv {
        envActor = declaredUser "owner"
        , envRecordedAt = at (fromGregorian 2027 3 1)
        , envBookZone = minutesToTimeZone 540
        , envIds = supplyFrom seed
        , envPeer = dummyPeer
        , envFounder = Just dummyFounder
        , envApproval = Nothing
        , envCredentialProofs = []
        , envProofAssertions = []
        , envProofDigest = sha256 ""
        , envDraft = False
        }


expectCommitted :: Either AppError (Committed r) -> IO (Committed r)
expectCommitted = either (fail . ("expected commit, got: " <>) . show) pure


-- | 先頭の要素。空ならテスト失敗。
firstOf :: [a] -> IO a
firstOf = maybe (fail "expected at least one element") pure . foldr (const . Just) Nothing


expectResolved :: Show e => Either e a -> IO a
expectResolved = either (fail . show) pure


isRejected :: Either AppError a -> Bool
isRejected (Left (Rejected _)) = True
isRejected _ = False


-- | ドメインに届く前に止まった詰め替えの問題（なければ空）。
requestErrors :: Either AppError a -> [RequestError]
requestErrors (Left (InvalidRequest es)) = es
requestErrors _ = []
