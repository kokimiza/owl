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
import Domain.Book.Revocation.Grounds
import Domain.Book.Transaction (TxHeader (..), TxLink (Merges))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId, Permission, rolePermissions)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id, Kind (KTx))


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

@binding@ は、境界の外でも受け入れる、権限を取り上げるだけの候補（MB7）で、返す集合に含めない。受け入れる失効は必ず数え、
受け入れない失効は数えない。断った失効を数えると、失効した端末が、断られる記録で、ほかの端末の記録を止められる。
-}
beyondRevocation :: Set (Id 'KTx) -> [AuthoredTx] -> [AuthoredTx] -> Set (Id 'KTx)
beyondRevocation binding canonical candidates = settle [] (Doubts (reliantOnCandidates grounds) Set.empty)
    where
        grounds = groundsOf canonical candidates
        -- 疑いを、同じ答えに戻るまで求め直す。初めは、候補が与えた権限で書いたものをすべて疑う。
        -- 並行する登録が互いを疑わせると、一つに決まらず、いくつかの答えを巡る。そのどれかで断るものは、すべて断る。
        -- 途中の一つを採ると、失効を数えない答えに当たり、失効した端末の Tx を受け入れることがあるため。
        -- 長く巡るときは、登録と失効の数に見合う回数で止め、それまでのどれかで断ったものを断る
        settle :: [(Doubts, Set (Id 'KTx))] -> Doubts -> Set (Id 'KTx)
        settle tried doubts
            | length tried > 2 * length (filter changesParties candidates) + 2 = foldMap snd tried
            | (_, _ : _) <- (earlier, returned) = foldMap snd (take (length earlier + 1) tried)
            | otherwise =
                settle
                    ((doubts, refused) : tried)
                    (Doubts groundless (refused <> reachable children (Set.toList refused)))
            where
                (earlier, returned) = break ((== doubts) . fst) tried
                beyond = beyondGiven grounds doubts canonical candidates
                refused = beyond `Set.difference` binding
                groundless = Set.filter (not . isGrounded grounds isSound) (reliantOnCandidates grounds)
                isSound i = i `Set.notMember` beyond && i `Set.notMember` doubtedTxs doubts
        children = childrenOf candidates
        changesParties = any isPartyChange . authoredEvents
        isPartyChange = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False


{- | 一段の判断で数えないもの。

* 書いた権限の由来が境界の外にある Tx。失効にも裏書きにも数えない。
* 受け入れない Tx と、その子孫。その失効は数えない。受け取った事実は示すので、裏書きには数える。
-}
data Doubts = Doubts {
    doubtedTxs :: Set (Id 'KTx)
    , refusedSoFar :: Set (Id 'KTx)
    }
    deriving stock Eq


{- | 'beyondRevocation' の一段。端末は、自分の権限の由来となった Tx を裏書きできない（失効した端末が、失効の前を装って登録した
仲間に、その登録を裏書きさせられるため）。
-}
beyondGiven
    :: Grounds
    -> Doubts
    -> [AuthoredTx]
    -> [AuthoredTx]
    -> Set (Id 'KTx)
beyondGiven grounds doubts canonical candidates =
    Set.fromList
        [ authoredId tx
        | tx <- candidates
        , revocation <- concatMap (\subject -> Map.findWithDefault [] subject revocations) (reliedOn tx)
        , not (tx `precedes` revocation)
        , authoredEpoch tx <= authoredEpoch revocation || not (tx `follows` revocation)
        , not (vouchedFor tx)
        ]
    where
        everything = canonical <> candidates
        counted = canonical <> filter ((`Set.notMember` doubtedTxs doubts) . authoredId) candidates
        effective = filter ((`Set.notMember` refusedSoFar doubts) . authoredId) counted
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
            MembershipEvent (OwnerRecovered peer _ _ _ _) -> [(peer, Set.insert (authoredId tx) (reach children [tx]))]
            _ -> []
        writings = Map.fromListWith (<>) [(authoredBy tx, Set.singleton (authoredId tx)) | tx <- everything]
        -- 失効・停止されたものごとの、それを記録した Tx
        revocations =
            Map.fromListWith
                (<>)
                [ (subject, [tx])
                | tx <- effective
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
        -- 書いた端末と権限の由来ごとの、その端末の Tx が基にしている Tx（裏書き）。権限の由来は除く。
        -- 失効した端末の Tx も、失効が知っているものは境界の内にあり、後の失効では裏書きでなくならない
        vouchedBy =
            Map.mapWithKey (\(_, grantors) txs -> ancestors txs `Set.difference` originsOf grounds grantors)
                . Map.fromListWith (<>)
                $ [ ((authoredBy tx, grantorsOf grounds (authoredId tx)), [tx])
                  | tx <- counted
                  , all (tx `precedes`) (Map.findWithDefault [] (RevokedPeerOf (authoredBy tx)) revocations)
                  , not (isMerge tx)
                  ]
        vouchedFor tx =
            or
                [ authoredId tx `Set.member` known
                | ((peer, _), known) <- Map.toList vouchedBy
                , peer /= authoredBy tx
                ]
        tx `precedes` revocation =
            authoredId tx == authoredId revocation
                || authoredId tx `Set.member` Map.findWithDefault Set.empty (authoredId revocation) precedents
        isMerge tx = case txLink (authoredHeader tx) of
            Merges _ _ -> True
            _ -> False
        tx `follows` revocation =
            authoredId tx `Set.member` Map.findWithDefault Set.empty (authoredId revocation) followers
        -- 失効・停止の Tx ごとの、その子孫と祖先
        followers = Map.fromList [(authoredId r, reach children [r]) | r <- concat (Map.elems revocations)]
        precedents = Map.fromList [(authoredId r, ancestors [r]) | r <- concat (Map.elems revocations)]
        children = childrenOf everything
        parents = Map.fromList [(authoredId tx, authoredParents tx) | tx <- everything]
        ancestors = reach parents
        reach edges = reachable edges . map authoredId


-- | 記録が失効・停止させるもの。@others@ は、新しい Owner ごとの、復旧が失効させる端末。
revokedBy :: (PeerId -> Set PeerId) -> DomainEvent -> [Revoked]
revokedBy others = \case
    MembershipEvent (PeerRevoked revoked _ _) -> [RevokedPeerOf revoked]
    -- 役割の変更は、新しい役割にない権限を取り上げる
    MembershipEvent (PeerRoleChanged peer role) ->
        [ LoweredPeerOf peer permission
        | permission <- [minBound ..]
        , permission `Set.notMember` rolePermissions role
        ]
    -- 復旧は、新しい Owner 以外のすべての端末を失効させる（復旧を書いた既存の端末も含む。6.22.2）
    MembershipEvent (OwnerRecovered owner _ _ _ _) -> map RevokedPeerOf (Set.toList (others owner))
    ActorEvent (ActorRetired actor _) -> [RetiredActorOf actor]
    ActorEvent (CredentialRevoked _ credential _) -> [RevokedCredentialOf credential]
    ActorEvent (ActorCredentialsReset _ credentials) -> map RevokedCredentialOf credentials
    _ -> []
