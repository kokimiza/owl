{- | Membership の実行側（設計書 6.22・9.8.3・9.10.2・9.10.3）。

端末の公開鍵の導出、Peer 認証の署名と検証、招待コードの符号化、
新端末への鍵配布（'KeyEnvelope'）を担う。判断そのものは 'Domain.Membership' が行い、
ここでは鍵の読み出しと署名・包装だけを行う。秘密鍵と Exporter の値は記録しない。
-}
module Infrastructure.Membership
    ( founderOf
    , ownPublicKeys
    , peerAuthMessage
    , signPeerProof
    , verifyPeerProof
    , membershipAuthenticator
    , isCurrentPeer
    , decodePairResponse
    , encodePairResponse
    , JoinedMembership (..)
    , signJoinedMembership
    , verifyJoinedMembership
    , loadJoinedMembership
    , discardJoinedMembership
    , provisionalMembership
    , saveJoinedMembership
    , InviteCode (..)
    , encodeInviteCode
    , decodeInviteCode
    , keyFingerprint
    , module Infrastructure.Store.KeyEnvelope
    , wrapKeysForMember
    , acceptKeyEnvelopes
    , ensurePeerKeys
    , pairingHmac
    , signPairPossession
    , verifyPairPossession
    , writeKeyEnvelopes
    , writeTrustedPins
    , adoptKeys
    , signingEpoch
    )
where

import Infrastructure.Membership.Current
import Infrastructure.Membership.Invite
import Infrastructure.Membership.Joined
import Infrastructure.Membership.Keys
import Infrastructure.Membership.Proof
import Infrastructure.Store.KeyEnvelope

