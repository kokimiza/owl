{- | Organization Root 鍵による Owner の復旧（9.8.5）。既存の構成員はすべて失効する。
利用者のパスキーの初期化を求めたときは、同じ記録で行う（6.25.8）。鍵の更新も同じ記録に
含める。復旧した端末だけが新しい鍵を受け取り、失効した端末は続きを読めない。
-}
module Application.Command.Membership.RecoverOwner
    ( recoverOwner
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Actor.Manage (actorContext)
import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.RecoverOwner
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipEpoch
    , membershipOrganization
    , nextDataKeyVersion
    , verifyRecoveryWith
    )

import Domain.Actor qualified as Actor


recoverOwner
    :: CommandEnv
    -> BookState
    -> RecoverOwnerRequest
    -> Either AppError (Committed RecoverOwnerResponse)
recoverOwner env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
        -- パスキーの初期化の権限は、同じ Tx の Organization Root 鍵の署名だけが示す（AU7）
        resetContext =
            (actorContext env state) {
                Actor.ctxRootSigned =
                    maybe
                        False
                        ( \org ->
                            verifyRecoveryWith
                                (recoverRootKey request)
                                org
                                (membershipEpoch (bookMembership state))
                                (recoverPeer request)
                                (recoverSigningKey request)
                                (recoverExchangeKey request)
                                (recoverSignature request)
                        )
                        (membershipOrganization (bookMembership state))
                }
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                ( RecoverOwner
                    (recoverPeer request)
                    (recoverSigningKey request)
                    (recoverExchangeKey request)
                    (recoverRootKey request)
                    (recoverSignature request)
                )
                :| [ WriteActor resetContext (Actor.RecoverOwner actor new)
                   | Just (actor, new) <- [recoverPasskey request]
                   ]
                <> [ WriteMembership
                        context {contextActor = recoverPeer request}
                        (RecordDataKeyRotation (nextDataKeyVersion (bookMembership state)))
                   ]
            )
    pure (respond committed (RecoverOwnerResponse . membershipEpoch . bookMembership))
