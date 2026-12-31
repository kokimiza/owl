{- | 端末の登録・失効・ペアリングの実行（設計書 6.22・9.8.3・9.8.4・9.10.3）。

判断は 'Domain.Membership' とアプリケーション層のユースケースが行い、ここでは
鍵の包装・配布、hushway との認証の仲立ち、復旧コードによる鍵の更新を組み合わせる。
招待の秘密は招待したプロセスのメモリにだけ置き、記録しない。
-}
module Infrastructure.OpenBook.Peers
    ( PeerError (..)
    , ensureOrganization
    , peerMembers
    , inviteAndWait
    , issueInvite
    , PairTerms (..)
    , admitJoiner
    , PendingJoin
    , pendingResponse
    , commitJoin
    , pairRequest
    , joinWithInvite
    , acceptPairResponse
    , changePeerRole
    , revokeWithRotation
    , rotateWithDistribution
    , openForRecovery
    , recoverOwnership
    , recoveryUses
    , RecoveryUse (..)
    , PasskeyReset (..)
    , Recovered (..)
    , InviteCode (..)
    , decodeInviteCode
    , encodeInviteCode
    , parsePeerAddress
    )
where

import Infrastructure.Membership
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Peers.Invite
import Infrastructure.OpenBook.Peers.Join
import Infrastructure.OpenBook.Peers.Recovery
import Infrastructure.OpenBook.Peers.Response
import Infrastructure.OpenBook.Peers.Rotation

