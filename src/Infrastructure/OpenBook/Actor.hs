{- | 本人確認を伴うユースケースの実行（設計書 6.25.5・6.25.8）。

実行の手順そのもの（下書き→証明・承認→確定）は 'prepareConfirmed' が持つ。
ここには、この端末のサインインの記録と、利用者の招待コードを置く。
-}
module Infrastructure.OpenBook.Actor
    ( runProofUseCase
    , runRecoveryUseCase
    , runInvitationUseCase
    , LocalSession (..)
    , loadLocalSession
    , saveLocalSession
    , clearLocalSession
    , currentClaim
    , SignInCeremony
    , beginSession
    , endSession
    , ActorInviteCode (..)
    , encodeActorInviteCode
    , decodeActorInviteCode
    , newInvitationSecret
    , newActorId
    , newSessionId
    )
where

import Domain.Actor (ActorId, InvitationSecret, LocalSession (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Actor.Invite
import Infrastructure.OpenBook.Actor.Session
import Infrastructure.OpenBook.Actor.SignIn
import Infrastructure.OpenBook.Session


-- | 所有の証明だけを伴って実行し、保存する（最初のパスキー・招待による参加）。
runProofUseCase
    :: OpenBook -> ProofCeremony -> UseCase r -> IO (Either Failure (OpenBook, r))
runProofUseCase session ceremony useCase =
    prepareConfirmed session Nothing ceremony useCase
        >>= either (pure . Left) (saveCommitted session)


{- | 復旧コードを伴って実行し、保存する（登録と役割の引き上げ。eyrie 設計書 8.11）。

保存が済んだら、新しい復旧コードを返す。呼び出し側は、それを利用者に控え直させる。
保存できなければ、元のコードがそのまま使える。コードを画面やログに出さない。
-}
runRecoveryUseCase
    :: OpenBook
    -> RecoveryCode
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (OpenBook, RecoveryCode, r))
runRecoveryUseCase session code ceremony useCase =
    prepareRecovery session code ceremony useCase >>= \case
        Left failure -> pure (Left failure)
        Right (prepared, nextCode) ->
            saveCommitted session prepared >>= \case
                Left failure -> pure (Left failure)
                Right (saved, result) -> pure (Right (saved, nextCode, result))


{- | 招待の秘密と、足すパスキーの所有の証明を伴って実行し、保存する（招待による参加）。

参加の記録には招待と新しいパスキーの両方が連名する。秘密は記録に残らない。
-}
runInvitationUseCase
    :: OpenBook -> InvitationSecret -> ProofCeremony -> UseCase r -> IO (Either Failure (OpenBook, r))
runInvitationUseCase session secret ceremony useCase =
    prepareInvitation session secret ceremony useCase
        >>= either (pure . Left) (saveCommitted session)


-- | 新しい利用者の識別子。
newActorId :: IO ActorId
newActorId = generateId
