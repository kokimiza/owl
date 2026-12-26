-- | 失効・停止の境界（設計書 6.22.2・6.25.6 の AU4、DEC-043）。
module Domain.Book.Revocation
    ( beyondRevocation
    )
where

import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry hiding (Actor, PeerId)
import Domain.Book.AuthoredTx
import Domain.Book.Transaction (TxHeader (..), TxLink (Merges))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id, Kind (KTx))


-- | 失効・停止の対象。
data Revoked
    = RevokedPeerOf PeerId
    | RetiredActorOf ActorId
    | RevokedCredentialOf CredentialId
    deriving stock (Eq, Ord)


{- | 正本の Tx（@canonical@）と今回昇格しようとする Tx（@candidates@）から、候補のうち受け入れられない Tx の ID を返す。

失効した端末・停止した利用者・停止したパスキーに頼る Tx は、失効・停止を記録した Tx の祖先にあるか、別の失効していない端末の
Tx の祖先にあるときだけ受け入れる。失効の Tx の子孫で、それより大きい Epoch を名乗るもの（登録し直した端末の Tx）だけは、
Epoch の検査に任せる。並行する系列の Epoch は比べられないので、大きいだけでは失効の後とみなさない。Epoch は書いた端末が選べる値で、
それだけでは失効・停止の後に作られた Tx と見分けられないため。書いた端末自身の後の Tx は裏書きに数えない。統合 Tx も数えない。
統合 Tx は誰が作っても同じ内容で、失効した端末が自分の Tx どうしを統合しても作れるため。
-}
beyondRevocation :: [AuthoredTx] -> [AuthoredTx] -> Set (Id 'KTx)
beyondRevocation canonical candidates =
    Set.fromList
        [ authoredId tx
        | tx <- candidates
        , revocation <- concatMap (\subject -> Map.findWithDefault [] subject revocations) (reliedOn tx)
        , authoredId tx /= authoredId revocation
        , authoredEpoch tx <= authoredEpoch revocation || not (tx `follows` revocation)
        , authoredId tx `Set.notMember` ancestors [revocation]
        , not (vouchedFor tx)
        ]
    where
        everything = canonical <> candidates
        authors = Set.fromList (map authoredBy everything)
        -- 失効・停止されたものごとの、それを記録した Tx
        revocations =
            Map.fromListWith
                (<>)
                [ (subject, [tx])
                | tx <- everything
                , subject <- concatMap (revokedBy authors) (authoredEvents tx)
                ]
        sessionCredentials =
            Map.fromList
                [ (termsSession (sessionTerms start), evidenceCredential (sessionEvidence start))
                | tx <- everything
                , ActorEvent (ActorSignedIn start) <- authoredEvents tx
                ]
        -- Tx が頼る端末・利用者・パスキー。名乗り（'Declared'）は本人確認を持たないので対象外
        reliedOn tx =
            RevokedPeerOf (authoredBy tx) : case txActor (authoredHeader tx) of
                User (Registered actor) -> [RetiredActorOf actor]
                User (SignedIn actor session) ->
                    RetiredActorOf actor
                        : foldMap (pure . RevokedCredentialOf) (Map.lookup session sessionCredentials)
                User (Approved actor evidence) ->
                    [RetiredActorOf actor, RevokedCredentialOf (evidenceCredential evidence)]
                _ -> []
        -- 失効していない端末ごとの、その端末の Tx が基にしている Tx（裏書き）
        vouchedBy =
            Map.map ancestors . Map.fromListWith (<>) $
                [ (authoredBy tx, [tx])
                | tx <- everything
                , RevokedPeerOf (authoredBy tx) `Map.notMember` revocations
                , not (isMerge tx)
                ]
        vouchedFor tx =
            any (Set.member (authoredId tx)) (Map.elems (Map.delete (authoredBy tx) vouchedBy))
        isMerge tx = case txLink (authoredHeader tx) of
            Merges _ _ -> True
            _ -> False
        tx `follows` revocation =
            authoredId tx `Set.member` Map.findWithDefault Set.empty (authoredId revocation) followers
        -- 失効・停止の Tx ごとの、その子孫
        followers = Map.fromList [(authoredId r, reach children [r]) | r <- concat (Map.elems revocations)]
        children =
            Map.fromListWith
                (<>)
                [ (parent, Set.singleton (authoredId tx))
                | tx <- everything
                , parent <- Set.toList (authoredParents tx)
                ]
        parents = Map.fromList [(authoredId tx, authoredParents tx) | tx <- everything]
        ancestors = reach parents
        -- たどって到達できる Tx（始点は含めない）
        reach edges starts = go Set.empty (concatMap (next . authoredId) starts)
            where
                next i = foldMap Set.toList (Map.lookup i edges)
                go seen [] = seen
                go seen (i : rest)
                    | i `Set.member` seen = go seen rest
                    | otherwise = go (Set.insert i seen) (next i <> rest)


-- | 記録が失効・停止させるもの。@authors@ は、これまでに記録を書いた端末。
revokedBy :: Set PeerId -> DomainEvent -> [Revoked]
revokedBy authors = \case
    MembershipEvent (PeerRevoked revoked _) -> [RevokedPeerOf revoked]
    -- 復旧は、新しい Owner 以外のすべての端末を失効させる（復旧を書いた既存の端末も含む。6.22.2）
    MembershipEvent (OwnerRecovered owner _ _ _) -> map RevokedPeerOf (Set.toList (Set.delete owner authors))
    ActorEvent (ActorRetired actor _) -> [RetiredActorOf actor]
    ActorEvent (CredentialRevoked _ credential _) -> [RevokedCredentialOf credential]
    ActorEvent (ActorCredentialsReset _ credentials) -> map RevokedCredentialOf credentials
    _ -> []
