-- | 認証器とのやり取りの失敗と、利用者に示す種類（設計書 6.25.10）。
module Infrastructure.Passkey.Failure
    ( PasskeyFailure (..)
    , PasskeyProblem (..)
    , passkeyProblem
    )
where

import Hasskey (BLEScanError (..), CTAPError (..), HasskeyError (..), TunnelError (..))


{- | 本人確認ができなかった理由。承認が必要な操作は、これで省かずに拒否する（AU5）。

QR コードの内容（bearer secret）は含めない。
-}
data PasskeyFailure
    = -- | スマートフォンとの確認が完了しなかった（E-ACT-002）
      PasskeyUnavailable HasskeyError
    | -- | 登録簿の鍵が使えない・登録結果が不正
      PasskeyCredentialInvalid
    | -- | 利用者がこの端末で中止した
      PasskeyCancelled
    deriving stock (Eq, Show)


-- | 利用者に示す失敗の区別（FR-ACT-006）。通信の詳細（例外の文面など）は含めない。
data PasskeyProblem
    = PasskeyTimedOut
    | PasskeyDeclined
    | -- | この端末で Bluetooth の受信ができない
      PasskeyUnsupported
    | PasskeyConnectionLost
    | -- | 応答を検証できない
      PasskeyRejected
    | PasskeyNotShown
    | PasskeyCancelledHere
    deriving stock (Bounded, Enum, Eq, Show)


passkeyProblem :: PasskeyFailure -> PasskeyProblem
passkeyProblem = \case
    PasskeyCredentialInvalid -> PasskeyRejected
    PasskeyCancelled -> PasskeyCancelledHere
    PasskeyUnavailable failure -> case failure of
        QRConfigurationFailed _ -> PasskeyNotShown
        QRDisplayFailed _ -> PasskeyNotShown
        ProximityFailed BLEScanTimedOut -> PasskeyTimedOut
        ProximityFailed (BLEAdvertisementRejected _) -> PasskeyRejected
        ProximityFailed _ -> PasskeyUnsupported
        ChannelFailed TunnelTimedOut -> PasskeyTimedOut
        ChannelFailed _ -> PasskeyConnectionLost
        AuthenticatorFailed (CTAPStatus status)
            | status `elem` declinedStatuses -> PasskeyDeclined
            | status `elem` timedOutStatuses -> PasskeyTimedOut
        AuthenticatorFailed _ -> PasskeyRejected
        VerificationFailed _ -> PasskeyRejected
        InvalidProximityTimeout _ -> PasskeyRejected
        InvalidUserIdLength _ -> PasskeyRejected
        InvalidChallengeLength _ -> PasskeyRejected
        NoMatchingCredentials -> PasskeyRejected
    where
        -- CTAP 2.1 §6.3：OPERATION_DENIED・KEEPALIVE_CANCEL・NOT_ALLOWED
        declinedStatuses = [0x27, 0x2D, 0x30]
        -- TIMEOUT・USER_ACTION_TIMEOUT・ACTION_TIMEOUT
        timedOutStatuses = [0x05, 0x2F, 0x3A]
