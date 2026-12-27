-- | 利用者の招待コード（設計書 6.25.8）。
module Infrastructure.OpenBook.Actor.Invite
    ( ActorInviteCode (..)
    , encodeActorInviteCode
    , decodeActorInviteCode
    , newInvitationSecret
    )
where

import Control.Monad (guard)
import Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Utf8 qualified as Utf8

import Domain.Actor
    ( BookId
    , InvitationId
    , InvitationSecret
    , OrganizationId
    , invitationSecretBytes
    , mkInvitationSecret
    )
import Domain.Shared.Id (Id (..))


-- 招待コード（6.25.6） -------------------------------------------------------

{- | 利用者の招待コード。組織・帳簿・招待・秘密・期限。

秘密を含むので表示は招待した側の一度だけ。'Show' では中身を示さない。
-}
data ActorInviteCode = ActorInviteCode {
    actorCodeOrganization :: OrganizationId
    , actorCodeBook :: BookId
    , actorCodeInvitation :: InvitationId
    , actorCodeSecret :: InvitationSecret
    , actorCodeExpiresAt :: UTCTime
    }
    deriving stock Eq


instance Show ActorInviteCode where
    show _ = "<利用者の招待コード>"


encodeActorInviteCode :: ActorInviteCode -> Text
encodeActorInviteCode code =
    T.intercalate
        "."
        [ "owl-actor-invite/1"
        , UUID.toText (unId (actorCodeOrganization code))
        , UUID.toText (unId (actorCodeBook code))
        , UUID.toText (unId (actorCodeInvitation code))
        , Utf8.decodeUtf8 (convertToBase Base16 (invitationSecretBytes (actorCodeSecret code)))
        , T.show (floor (utcTimeToPOSIXSeconds (actorCodeExpiresAt code)) :: Integer)
        ]
    where
        unId (Id u) = u


decodeActorInviteCode :: Text -> Maybe ActorInviteCode
decodeActorInviteCode text = case T.splitOn "." text of
    ["owl-actor-invite/1", org, book, invitation, secret, expiry] -> do
        org' <- Id <$> UUID.fromText org
        book' <- Id <$> UUID.fromText book
        invitation' <- Id <$> UUID.fromText invitation
        secret' <-
            either
                (const Nothing)
                (\raw -> mkInvitationSecret raw)
                (convertFromBase Base16 (TE.encodeUtf8 secret))
        expiry' <- readInteger expiry
        guard (expiry' > 0)
        pure
            ( ActorInviteCode
                org'
                book'
                invitation'
                secret'
                (posixSecondsToUTCTime (fromIntegral (expiry' :: Integer)))
            )
    _ -> Nothing
    where
        readInteger t = case reads (T.unpack t) of
            [(n, "")] -> Just n
            _ -> Nothing


-- | 招待の秘密を新しく作る（32 バイト）。記録するのはハッシュだけ。
newInvitationSecret :: IO InvitationSecret
newInvitationSecret = do
    bytes <- getRandomBytes 32
    case mkInvitationSecret bytes of
        Just secret -> pure secret
        Nothing -> newInvitationSecret
