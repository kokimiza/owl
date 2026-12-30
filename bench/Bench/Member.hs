-- | 利用者と端末のベンチ。
module Bench.Member (memberBenchmarks) where

import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (fromWords)
import Test.Tasty.Bench

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T

import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (mkReason)

import Domain.Actor qualified as Actor
import Domain.Membership qualified as Membership


memberBenchmarks :: [Benchmark]
memberBenchmarks =
    [ bgroup
        "actor"
        [ bench "register 200 actors with passkeys" (whnf (length . show . actorRegistry) 200)
        , bench "verify 200 approvals" (whnf verifyApprovals (actorRegistry 200))
        ]
    , bgroup
        "membership"
        [ bench
            "judge 200 members at their epoch"
            (whnf judgeMembers (membershipState 200))
        , bench
            "decide a revocation among 200 members"
            (whnf decideRevocation (membershipState 200))
        ]
    ]


-- | 利用者 n 人（先頭が Owner）と、各人のパスキー一つ。Epoch は操作ごとに進める。
actorRegistry :: Int -> Actor.ActorRegistry
actorRegistry n = foldl' step (Actor.emptyRegistry actorOrg) (zip [0 ..] (concatMap commands [1 .. n]))
    where
        commands i =
            [ Actor.RegisterActor
                (actorOf i)
                (T.pack ("actor " <> show i))
                (if i == 1 then Actor.Owner else Actor.Member)
            , Actor.AddCredential (actorOf i) (Actor.NewCredential (credentialOf i) (publicKeyOf i) "phone")
            ]
        step reg (e, cmd) =
            let
                context = (actorContext (Epoch e)) {Actor.ctxProofs = proofsFor cmd}
            in
                either (const reg) (foldl' (flip (Actor.applyEvent (Epoch e))) reg) (Actor.decide context cmd reg)
        proofsFor = \case
            Actor.AddCredential _ new ->
                [ PasskeyAssertion
                    actorOrg
                    (Actor.newCredentialKey new)
                    actorProofDigest
                    True
                    (evidenceOf' (Actor.newCredentialId new))
                ]
            _ -> []


verifyApprovals :: Actor.ActorRegistry -> Int
verifyApprovals reg =
    length
        [ ()
        | i <- [1 .. 200]
        , let
            digest = sha256Text ("tx-" <> T.show i)
        , Right _ <-
            [ Actor.verifyApproval
                reg
                (Epoch 1000)
                digest
                (actorOf i)
                (PasskeyAssertion actorOrg (publicKeyOf i) digest True (evidenceOf' (credentialOf i)))
            ]
        ]


actorOrg :: Actor.OrganizationId
actorOrg = Id (fromWords 1 2 3 4)


actorOf :: Int -> Actor.ActorId
actorOf i = Id (fromWords 9 9 9 (fromIntegral i))


credentialOf :: Int -> Actor.CredentialId
credentialOf i = fromMaybe (error "bench credential") (Actor.mkCredentialId (BC.pack (show i)))


publicKeyOf :: Int -> Actor.PasskeyPublicKey
publicKeyOf i =
    fromMaybe
        (error "bench key")
        (Actor.mkPasskeyPublicKey (BS.cons 4 (BS.replicate 64 (fromIntegral i))))


evidenceOf' :: Actor.CredentialId -> Actor.PasskeyEvidence
evidenceOf' c = Actor.PasskeyEvidence c "authData" "clientData" "signature"


actorProofDigest :: Digest 'CredentialProofPurpose
actorProofDigest = sha256Text "bench proof"


actorContext :: Epoch -> Actor.ActorContext
actorContext e =
    Actor.ActorContext {
        Actor.ctxBook = Id (fromWords 5 6 7 8)
        , Actor.ctxPeer = Id (fromWords 5 6 7 9)
        , Actor.ctxEpoch = e
        , Actor.ctxRecordedAt = UTCTime (fromGregorian 2026 12 11) 0
        , Actor.ctxApproval = Nothing
        , Actor.ctxRootSigned = False
        , Actor.ctxProofDigest = actorProofDigest
        , Actor.ctxProofs = []
        , Actor.ctxDraft = False
        }


-- | 端末 n 台の組織（先頭が Owner）。登録はイベントの適用で組み立てる。
membershipState :: Int -> Membership.MembershipState
membershipState n =
    foldl'
        Membership.applyEvent
        ( Membership.applyEvent
            Membership.emptyMembership
            ( Membership.OrganizationCreated
                (Id (fromWords 1 2 3 4))
                (keyOf 250)
                (peerOf (0 :: Int))
                (signingOf (0 :: Int))
                (exchangeOf (0 :: Int))
            )
        )
        [ Membership.PeerAdded
            (Id (fromWords 5 6 7 (fromIntegral i)))
            (peerOf i)
            (signingOf i)
            (exchangeOf i)
            Membership.Bookkeeper
        | i <- [1 .. n]
        ]
    where
        peerOf i = Id (fromWords 9 10 11 (fromIntegral i))
        keyOf i =
            fromMaybe (error "bench root key") (Membership.mkOrganizationRootKey (BS.replicate 32 i))
        signingOf i =
            fromMaybe
                (error "bench signing key")
                (Membership.mkMemberSigningKey (BS.pack (replicate 31 1 <> [fromIntegral i])))
        exchangeOf i =
            fromMaybe
                (error "bench exchange key")
                (Membership.mkMemberExchangeKey (BS.pack (replicate 31 2 <> [fromIntegral i])))


judgeMembers :: Membership.MembershipState -> Int
judgeMembers state =
    length
        [ ()
        | i <- [1 .. 200 :: Int]
        , Membership.hasPermissionAt
            (Id (fromWords 9 10 11 (fromIntegral i)))
            Membership.WriteAccounting
            (Membership.membershipEpoch state)
            state
        ]


decideRevocation :: Membership.MembershipState -> Int
decideRevocation state =
    either
        length
        length
        ( Membership.decide
            (Membership.MembershipContext (Id (fromWords 9 10 11 0)) (UTCTime (fromGregorian 2027 1 1) 0) False)
            ( Membership.RevokePeer
                (Id (fromWords 9 10 11 200))
                (either (error "bench reason") id (mkReason "bench"))
                Nothing
                2
            )
            state
        )
