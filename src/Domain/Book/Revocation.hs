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
import Domain.Book.Merge.Identity (mergePeer)
import Domain.Book.Transaction (TxHeader (..), TxLink (Merges))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId, Permission, rolePermissions)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id, Kind (KTx))

import Domain.Membership qualified as Membership


-- | 失効・停止の対象。
data Revoked
    = RevokedPeerOf PeerId
    | -- | 役割の引き下げで取り上げた、端末の一つの権限
      LoweredPeerOf PeerId Permission
    | RetiredActorOf ActorId
    | RevokedCredentialOf CredentialId
    deriving stock (Eq, Ord)


{- | 正本の Tx（@canonical@）と今回昇格しようとする Tx（@candidates@）から、候補のうち受け入れられない Tx の ID を返す。

失効した端末・停止した利用者・停止したパスキーに頼る Tx と、役割の引き下げで取り上げられた権限が要る Tx は、失効・停止を記録した Tx の祖先にあるか、別の失効していない端末の
Tx の祖先にあるときだけ受け入れる。失効の Tx の子孫で、それより大きい Epoch を名乗るもの（登録し直した端末の Tx）だけは、
Epoch の検査に任せる。並行する系列の Epoch は比べられないので、大きいだけでは失効の後とみなさない。Epoch は書いた端末が選べる値で、
それだけでは失効・停止の後に作られた Tx と見分けられないため。書いた端末自身の後の Tx は裏書きに数えない。統合 Tx も数えない。
統合 Tx は誰が作っても同じ内容で、失効した端末が自分の Tx どうしを統合しても作れるため。
-}
beyondRevocation :: [AuthoredTx] -> [AuthoredTx] -> Set (Id 'KTx)
beyondRevocation canonical candidates = settle (Map.size grants + 1) (Map.keysSet grants)
    where
        -- 今回の候補だけが与える権限と、与えた Tx。正本で既に持っていた権限は含めない
        grants =
            Map.fromListWith
                (<>)
                [ (granted, [tx])
                | tx <- candidates
                , granted <- concatMap grantedBy (authoredEvents tx)
                , granted `Set.notMember` heldBefore
                ]
        heldBefore =
            Set.fromList (concatMap grantedBy recorded)
                `Set.difference` Set.fromList (concatMap withdrawnBy recorded)
        recorded = concatMap authoredEvents canonical
        -- 疑わしい権限（与えた Tx が境界の外にある）を、変わらなくなるまで求め直す。初めはすべてを疑う
        settle :: Int -> Set (PeerId, Permission) -> Set (Id 'KTx)
        settle remaining doubted
            | remaining <= 0 || doubted' == doubted = beyond
            | otherwise = settle (remaining - 1) doubted'
            where
                beyond = beyondGiven origins (null . Set.intersection doubted . exercisedBy) canonical candidates
                doubted' = Map.keysSet (Map.filter (not . any isSound) grants)
                isSound tx = authoredId tx `Set.notMember` beyond && null (Set.intersection doubted (exercisedBy tx))
        -- その Tx を書いた権限の由来となった候補（与えた端末の権限の由来も含む）
        origins = go Set.empty . Set.toList
            where
                go seen [] = seen
                go seen (granted : rest) =
                    let
                        new = [t | t <- Map.findWithDefault [] granted grants, authoredId t `Set.notMember` seen]
                    in
                        go
                            (seen <> Set.fromList (map authoredId new))
                            (concatMap (Set.toList . exercisedBy) new <> rest)
        grantedBy = \case
            MembershipEvent (PeerAdded _ peer _ _ role) -> permissionsOf peer role
            MembershipEvent (PeerRoleChanged peer role) -> permissionsOf peer role
            MembershipEvent (OrganizationCreated _ _ peer _ _) -> permissionsOf peer Membership.Owner
            MembershipEvent (OwnerRecovered peer _ _ _) -> permissionsOf peer Membership.Owner
            _ -> []
        withdrawnBy = \case
            MembershipEvent (PeerRevoked peer _) -> map (peer,) [minBound ..]
            MembershipEvent (PeerRoleChanged peer role) ->
                map (peer,) (filter (`Set.notMember` rolePermissions role) [minBound ..])
            _ -> []
        permissionsOf peer role = map (peer,) (Set.toList (rolePermissions role))


{- | 'beyondRevocation' の一段。@isCounted@ に当たる Tx だけを、失効と裏書きに数える。@origins@ は、権限の由来となった Tx で、
その端末は自分の由来を裏書きできない（失効した端末が、失効の前を装って登録した仲間に、その登録を裏書きさせられるため）。
-}
beyondGiven
    :: (Set (PeerId, Permission) -> Set (Id 'KTx))
    -> (AuthoredTx -> Bool)
    -> [AuthoredTx]
    -> [AuthoredTx]
    -> Set (Id 'KTx)
beyondGiven origins isCounted canonical candidates =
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
        counted = canonical <> filter isCounted candidates
        -- 復旧が失効させる端末。復旧の後に加わった端末と、著者のない統合 Tx は含めない。
        -- 復旧の前からいた端末は、復旧の後にだけ書いていても含める（古い Epoch を名乗って書けるため）
        revokedByRecovery owner recovery =
            Set.delete mergePeer (Map.keysSet writings) `Set.difference` admittedFrom (Set.singleton owner)
            where
                after = reach children [recovery]
                later = [tx | tx <- everything, authoredId tx `Set.member` after]
                -- 新しい Owner から登録をたどれる端末。復旧で失効した端末どうしが登録し合っても、数えない
                admittedFrom trusted
                    | next == trusted = trusted
                    | otherwise = admittedFrom next
                    where
                        next =
                            trusted
                                <> Set.fromList
                                    [ peer
                                    | tx <- later
                                    , (peer, known) <- concatMap (admissionsIn trusted tx) (authoredEvents tx)
                                    , all (`Set.isSubsetOf` known) (Map.lookup peer writings)
                                    ]
        -- その記録で加わった端末と、加わった後に書いたといえる Tx。復旧の記録は、復旧する端末自身が書く
        admissionsIn trusted tx = \case
            MembershipEvent (PeerAdded _ peer _ _ _)
                | authoredBy tx `Set.member` trusted -> [(peer, reach children [tx])]
            MembershipEvent (OwnerRecovered peer _ _ _) -> [(peer, Set.insert (authoredId tx) (reach children [tx]))]
            _ -> []
        writings = Map.fromListWith (<>) [(authoredBy tx, Set.singleton (authoredId tx)) | tx <- everything]
        -- 失効・停止されたものごとの、それを記録した Tx
        revocations =
            Map.fromListWith
                (<>)
                [ (subject, [tx])
                | tx <- counted
                , subject <- concatMap (revokedBy (`revokedByRecovery` tx)) (authoredEvents tx)
                ]
        sessionCredentials =
            Map.fromList
                [ (termsSession (sessionTerms start), evidenceCredential (sessionEvidence start))
                | tx <- everything
                , ActorEvent (ActorSignedIn start) <- authoredEvents tx
                ]
        -- Tx が頼る端末・利用者・パスキー。名乗り（'Declared'）は本人確認を持たないので対象外
        reliedOn tx =
            RevokedPeerOf (authoredBy tx)
                : map (LoweredPeerOf (authoredBy tx)) (requiredPermissions tx) <> case txActor (authoredHeader tx) of
                    User (Registered actor) -> [RetiredActorOf actor]
                    User (SignedIn actor session) ->
                        RetiredActorOf actor
                            : foldMap (pure . RevokedCredentialOf) (Map.lookup session sessionCredentials)
                    User (Approved actor evidence) ->
                        [RetiredActorOf actor, RevokedCredentialOf (evidenceCredential evidence)]
                    _ -> []
        -- 失効していない端末と使った権限ごとの、その端末の Tx が基にしている Tx（裏書き）。権限の由来は除く
        vouchedBy =
            Map.mapWithKey (\(_, exercised) txs -> ancestors txs `Set.difference` origins exercised)
                . Map.fromListWith (<>)
                $ [ ((authoredBy tx, exercisedBy tx), [tx])
                  | tx <- counted
                  , RevokedPeerOf (authoredBy tx) `Map.notMember` revocations
                  , not (isMerge tx)
                  ]
        vouchedFor tx =
            or
                [ authoredId tx `Set.member` known
                | ((peer, _), known) <- Map.toList vouchedBy
                , peer /= authoredBy tx
                ]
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


{- | Tx を書くのに使った、書いた端末の権限。組織の作成と Owner の復旧は、端末の権限ではなく Organization Root 鍵による
（6.22.3 の MB2、9.8.5）。
-}
exercisedBy :: AuthoredTx -> Set (PeerId, Permission)
exercisedBy tx
    | any isRooted (authoredEvents tx) = Set.empty
    | otherwise = Set.fromList (map (authoredBy tx,) (requiredPermissions tx))
    where
        isRooted = \case
            MembershipEvent OrganizationCreated {} -> True
            MembershipEvent OwnerRecovered {} -> True
            _ -> False


-- | 記録が失効・停止させるもの。@others@ は、新しい Owner ごとの、復旧が失効させる端末。
revokedBy :: (PeerId -> Set PeerId) -> DomainEvent -> [Revoked]
revokedBy others = \case
    MembershipEvent (PeerRevoked revoked _) -> [RevokedPeerOf revoked]
    -- 役割の変更は、新しい役割にない権限を取り上げる
    MembershipEvent (PeerRoleChanged peer role) ->
        [ LoweredPeerOf peer permission
        | permission <- [minBound ..]
        , permission `Set.notMember` rolePermissions role
        ]
    -- 復旧は、新しい Owner 以外のすべての端末を失効させる（復旧を書いた既存の端末も含む。6.22.2）
    MembershipEvent (OwnerRecovered owner _ _ _) -> map RevokedPeerOf (Set.toList (others owner))
    ActorEvent (ActorRetired actor _) -> [RetiredActorOf actor]
    ActorEvent (CredentialRevoked _ credential _) -> [RevokedCredentialOf credential]
    ActorEvent (ActorCredentialsReset _ credentials) -> map RevokedCredentialOf credentials
    _ -> []
