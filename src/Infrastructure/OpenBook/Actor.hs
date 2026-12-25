{- | 本人確認を伴うユースケースの実行（設計書 6.25.5・6.25.8）。

実行の手順そのもの（下書き→証明・承認→確定）は 'prepareConfirmed' が持つ。
ここには、この端末のサインインの記録と、利用者の招待コードを置く。
-}
module Infrastructure.OpenBook.Actor
    ( runProofUseCase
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

import Domain.Actor (ActorId, LocalSession (..))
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


-- | 新しい利用者の識別子。
newActorId :: IO ActorId
newActorId = generateId
