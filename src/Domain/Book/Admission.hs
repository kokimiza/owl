{- | 受け取った Tx を正本に受け入れるかの判断（設計書 9.11.6）。

署名と形式を確かめ終えた候補を、親から順に、正本と、先に受け入れた候補の上で判断する。書いた端末の権限も、ここで判断する。
パスキーの暗号の検証は基盤が行い、結果だけを受け取る。
-}
module Domain.Book.Admission
    ( ReceivedTx (..)
    , AdmissionRefusal (..)
    , Admission (..)
    , admitReceived
    )
where

import Control.Monad (foldM, unless, when)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.RecordedEvents (ActorRefusal)
import Domain.Book (BookCommand (WriteJournal), decideReceived)
import Domain.Book.AuthoredTx
import Domain.Book.Merge (Merged (..), mergeBranches)
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Book.RedactionScope (declaredValues)
import Domain.Book.Revocation (beyondRevocation)
import Domain.Book.State (BookState, applyEvent, bookMembership, emptyBookState)
import Domain.Book.Transaction (TxLink (..))
import Domain.Book.TxHistory
import Domain.Book.Withdrawal (isWithdrawalOnly)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), membershipDataKeyVersion)
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Id (Id, Kind (KTx))

import Domain.Book.Transaction qualified as Tx
import Domain.Ledger.Journal qualified as Journal


-- | 正本の Tx か、受け取った候補。
data ReceivedTx = ReceivedTx {
    receivedAuthored :: AuthoredTx
    , receivedDigest :: TxDigest
    , receivedParents :: Map (Id 'KTx) TxDigest
    -- ^ 書いた端末が見ていた親の内容
    , receivedErased :: Set Int
    -- ^ 欠けている値の番号
    }
    deriving stock (Eq, Show)


data AdmissionRefusal
    = -- | 親がまだ受け入れられていない。届けば判断し直す
      ParentNotAdmitted
    | -- | 値が欠けていて、その抹消の宣言がまだ届いていない（9.15.3）
      ErasureNotDeclared
    | -- | 同じ Tx ID で内容が違う（9.3.4）
      ConflictingContent
    | -- | 親の内容が違う・循環する・統合 Tx が親の集合から導いたものと違う
      BrokenGraph
    | -- | 正本に加えると帳簿を再生できない（別の帳簿の記録・空の Tx・帳簿の二重の作成など）
      NotReplayable
    | -- | 書いた端末が、祖先だけを再生した帳簿の上で有効な構成員でない・記録の権限がない
      AuthorRefused AuthorRefusal
    | -- | 失効・停止・役割の引き下げの境界の外にある（6.22.2・6.25.6、DEC-043）
      BeyondRevocation
    | ActorRefused ActorRefusal
    deriving stock (Eq, Show)


data Admission = Admitted | AlreadyHeld
    deriving stock (Eq, Show)


{- | 候補をすべて判断し、受け入れるものを親が先の順に、続けて受け入れないものを返す。

@label@ は候補を呼び出し側の値と結び付ける。@checkActor@ は、祖先だけを再生した帳簿の上での本人確認。
値の欠けた Tx は、その抹消の宣言も一緒に受け入れられるときだけ受け入れる。宣言は子孫にあるので、まとめて判断し、
宣言のないものを外してから判断し直す。
-}
admitReceived
    :: (BookState -> label -> Either ActorRefusal ())
    -> Map (Id 'KTx) ReceivedTx
    -> [(label, ReceivedTx)]
    -> [(label, ReceivedTx, Either AdmissionRefusal Admission)]
admitReceived checkActor canonical candidates
    | Set.null beyond = judged
    | otherwise =
        judgeTogether checkActor canonical [(label, tx) | (label, tx) <- candidates, isWithin tx]
            <> [(label, tx, Left BeyondRevocation) | (label, tx) <- candidates, not (isWithin tx)]
    where
        judged = judgeTogether checkActor canonical candidates
        verified = Map.fromList [(idOf tx, tx) | (_, tx, Right Admitted) <- judged]
        isWithin tx = idOf tx `Set.notMember` beyond
        beyond =
            beyondRevocation
                (Map.keysSet (Map.filter (isBindingWithdrawal (canonical <> verified)) verified))
                (receivedAuthored <$> Map.elems canonical)
                (receivedAuthored <$> Map.elems verified)


{- | 境界の外でも効かせる記録か。書いた時点の帳簿の上で、端末の権限を取り上げるだけのもの。並行して互いを失効させたら、
両方の失効を効かせる（MB7）。届いた順で一方だけを採ると、端末ごとに構成員が違ったままになる。

鍵の更新は、書いた端末を失効させた（または下げた）記録が、その時点で進められた次の版までに限る。それより先まで受け入れると、
だれにも配られない版を積み上げて、すべての端末を待たせられる（CR4）。相手の記録に鍵の更新があるかどうかは見ない。見ると、
失効した端末が、鍵の更新のない記録で相手を取り上げるだけで、自分の失効を断らせられる。
-}
isBindingWithdrawal :: Map (Id 'KTx) ReceivedTx -> ReceivedTx -> Bool
isBindingWithdrawal known tx = any lowersPeer events && isWithdrawing && (null rotations || any reaches limits)
    where
        author = authoredBy (receivedAuthored tx)
        events = authoredEvents (receivedAuthored tx)
        lowersPeer = \case
            MembershipEvent PeerRevoked {} -> True
            MembershipEvent PeerRoleChanged {} -> True
            _ -> False
        isWithdrawing = either (const False) (`isWithdrawalOnly` events) (ancestorBook known tx)
        rotations = [version | MembershipEvent (DataKeyRotated version) <- events]
        reaches limit = all (<= limit) rotations
        limits =
            [ membershipDataKeyVersion (bookMembership book) + 1
            | other <- Map.elems known
            , authoredBy (receivedAuthored other) /= author
            , any (isAgainst author) (authoredEvents (receivedAuthored other))
            , Right book <- [ancestorBook known other]
            ]
        isAgainst peer = \case
            MembershipEvent (PeerRevoked target _ _) -> target == peer
            MembershipEvent (PeerRoleChanged target _) -> target == peer
            _ -> False


-- | 境界のほかの判断。
judgeTogether
    :: (BookState -> label -> Either ActorRefusal ())
    -> Map (Id 'KTx) ReceivedTx
    -> [(label, ReceivedTx)]
    -> [(label, ReceivedTx, Either AdmissionRefusal Admission)]
judgeTogether checkActor canonical = go
    where
        go candidates
            | null undeclared = judged <> [(label, tx, Left ParentNotAdmitted) | (label, tx) <- orphans]
            | otherwise =
                go [(label, tx) | (label, tx, _) <- kept]
                    <> [(label, tx, Left ErasureNotDeclared) | (label, tx, _) <- undeclared]
            where
                (ordered, orphans) = parentsFirst (Map.keysSet canonical) candidates
                judged = judgeInOrder checkActor canonical ordered
                declared =
                    declaredValues . map (authoredEvents . receivedAuthored) $
                        Map.elems canonical <> [tx | (_, tx, Right Admitted) <- judged]
                isUndeclared (_, tx, verdict) =
                    verdict == Right Admitted
                        && not (receivedErased tx `Set.isSubsetOf` Map.findWithDefault Set.empty (idOf tx) declared)
                (undeclared, judgedRest) = partition isUndeclared judged
                kept = judgedRest <> [(label, tx, Left ParentNotAdmitted) | (label, tx) <- orphans]


idOf :: ReceivedTx -> Id 'KTx
idOf = authoredId . receivedAuthored


-- | 親が先に並ぶ順と、親がどこにもない候補。
parentsFirst
    :: Set (Id 'KTx) -> [(label, ReceivedTx)] -> ([(label, ReceivedTx)], [(label, ReceivedTx)])
parentsFirst available candidates = case partition (isReady . snd) candidates of
    ([], orphans) -> ([], orphans)
    (ready, rest) -> first (ready <>) (parentsFirst (available <> Set.fromList (map (idOf . snd) ready)) rest)
    where
        isReady tx = Map.keysSet (receivedParents tx) `Set.isSubsetOf` available


-- | 先に判断した候補の結果が、後の候補（子・重複）の判断に効く。
judgeInOrder
    :: (BookState -> label -> Either ActorRefusal ())
    -> Map (Id 'KTx) ReceivedTx
    -> [(label, ReceivedTx)]
    -> [(label, ReceivedTx, Either AdmissionRefusal Admission)]
judgeInOrder checkActor canonical = go canonical
    where
        go _ [] = []
        go known ((label, tx) : rest) = (label, tx, verdict) : go known' rest
            where
                verdict = judge (`checkActor` label) known tx
                known' = if verdict == Right Admitted then Map.insert (idOf tx) tx known else known


judge
    :: (BookState -> Either ActorRefusal ())
    -> Map (Id 'KTx) ReceivedTx
    -> ReceivedTx
    -> Either AdmissionRefusal Admission
judge checkActor known tx = case Map.lookup (idOf tx) known of
    Just held
        | receivedDigest held == receivedDigest tx -> Right AlreadyHeld
        | otherwise -> Left ConflictingContent
    Nothing -> do
        unless
            (Map.keysSet (receivedParents tx) `Set.isSubsetOf` Map.keysSet known)
            (Left ParentNotAdmitted)
        when
            (or (Map.intersectionWith (/=) (receivedParents tx) (receivedDigest <$> known)))
            (Left BrokenGraph)
        unless (isGenuineMerge known tx) (Left BrokenGraph)
        -- 本人確認と端末の権限は、書いた端末が見ていた帳簿（祖先だけの再生）で行う。並行する系列の変更を混ぜない
        ancestor <- first toRefusal (ancestorBook known tx)
        first ActorRefused (checkActor ancestor)
        _ <- first toRefusal (replay history)
        first AuthorRefused (judgeAuthorship (bookMembership ancestor) (receivedAuthored tx))
        -- 帳簿を開くときと同じ判定。ここで受け入れると、以後この帳簿を開けない
        unless
            (isMembershipAuthorized (bookMembership ancestor) (receivedAuthored tx))
            (Left (AuthorRefused NotPermitted))
        _ <- foldM checkPosting ancestor (authoredEvents (receivedAuthored tx))
        pure Admitted
    where
        -- 同じ Tx の下書きを反映した時点で、祖先の締めと貸借を確かめる。
        checkPosting state event = do
            case event of
                JournalEvent (Journal.JournalPosted i _) -> do
                    _ <- first (const NotReplayable) (decideReceived (WriteJournal (Journal.Post i [])) state)
                    pure ()
                _ -> pure ()
            pure (applyEvent state event)

        history = historyOf (tx : Map.elems known)
        toRefusal = \case
            BrokenLineage _ -> BrokenGraph
            ReplayFailed _ -> NotReplayable


-- | 祖先だけを再生した帳簿。
ancestorBook :: Map (Id 'KTx) ReceivedTx -> ReceivedTx -> Either HistoryError BookState
ancestorBook known tx
    | null parents = Right emptyBookState
    | otherwise = replay [entry | entry@(header, _) <- history, Tx.txId header `Set.member` ids]
    where
        parents = authoredParents (receivedAuthored tx)
        history = historyOf (Map.elems known)
        ids = unionOfAncestors history parents


historyOf :: [ReceivedTx] -> TxHistory
historyOf txs = [(authoredHeader tx, authoredEvents tx) | ReceivedTx {receivedAuthored = tx} <- txs]


{- | 統合 Tx なら、親の集合から導いたものと同じか。統合は会計上の判断を含まない（9.3.3）。

統合は親の集合だけで決まるので、この端末にだけある系列を混ぜずに計算し直す。
-}
isGenuineMerge :: Map (Id 'KTx) ReceivedTx -> ReceivedTx -> Bool
isGenuineMerge known ReceivedTx {receivedAuthored = tx} = case Tx.txLink (authoredHeader tx) of
    Merges parents@(local :| _) _ ->
        authoredBy tx == mergePeer
            && authoredEpoch tx == mergeEpoch
            && null (authoredEvents tx)
            && Right (authoredHeader tx)
                == first (const ()) (mergedTx <$> mergeBranches local (receivedDigest <$> known) (reachable parents))
    _ -> True
    where
        history = historyOf (Map.elems known)
        reachable parents = filter ((`Set.member` ids) . Tx.txId . fst) history
            where
                ids = unionOfAncestors history (toList parents)
