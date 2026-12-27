{-# LANGUAGE MultiWayIf #-}

-- | 開いた保存オブジェクトを Tx として検証し、帳簿に組み立てる。
module Infrastructure.Store.Tx.Assemble
    ( isCanonicalTx
    , attestedTx
    , challengeOf
    , assemble
    , validateActorForLoad
    )
where

import Control.Monad (foldM, unless, when)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book
import Domain.Book.AuthoredTx (isMembershipAuthorized)
import Domain.Book.RedactionScope (declaredValues)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (ManifestHash, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.ActorValidation (validateActorTx)
import Infrastructure.Codec
    ( TxBody (..)
    , authoredTx
    , decodeTxBody
    , encodeTxBodyWithProofs
    , recordMigration
    )
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object
    ( VerifiedObject
    , verifiedBody
    , verifiedBodyBytes
    , verifiedErased
    , verifiedKind
    , verifiedSigned
    , verifiedSlots
    )
import Infrastructure.Store.Tx.Observation
import Infrastructure.Store.Tx.Stored


-- | 復号した値を再び符号化して、元の表現と一致するか（9.2.3）。
isCanonicalTx :: VerifiedObject -> TxBody -> Bool
isCanonicalTx v tx =
    ( recordMigration (bodyMigratedFrom tx)
        <$> encodeTxBodyWithProofs
            (`Map.lookup` bodyParents tx)
            (bodyPeer tx)
            (bodyEpoch tx)
            (bodyHeader tx)
            (bodyEvents tx)
            (bodyCredentialProofs tx)
    )
        == Right (verifiedBody v)


{- | 復号したオブジェクトを Tx として読む。TxDigest は body の正規形のバイト列から計算する。
正規化の照合（符号化し直して一致するか）は、検証の証明がないときだけ呼び出し側が行う。
-}
attestedTx :: BookId -> Maybe UUID -> VerifiedObject -> Either String StoredTx
attestedTx book named v = do
    objectId <- maybe (Left "ファイル名がオブジェクトの ID でない") Right named
    when (verifiedKind v /= "Tx") (Left ("Tx でない：" <> T.unpack (verifiedKind v)))
    tx <- decodeTxBody (verifiedBody v)
    when (txBook (bodyHeader tx) /= book) (Left "他の帳簿の Tx")
    pure $!
        StoredTx
            tx
            (sha256 (verifiedBodyBytes v))
            objectId
            (verifiedSlots v)
            (verifiedErased v)
            Set.empty
            (challengeOf tx (verifiedSigned v))


-- | 証拠のダイジェストの対象にする、署名した body。証拠のない Tx では持たない（読込の間、全件の body を残さない）。
challengeOf :: TxBody -> Value -> Maybe Value
challengeOf tx signed = case txActor (bodyHeader tx) of
    User (Approved _ _) -> Just signed
    _
        | null (bodyCredentialProofs tx) -> Nothing
        | otherwise -> Just signed


-- | 目録の照合・親の 'TxDigest' の照合・線形化・再生（純粋）。
assemble
    :: BookId
    -> Map (Id 'KTx) StoredTx
    -> Maybe (Manifest, ManifestHash)
    -> Map UUID Word64
    -> Maybe RollbackSign
    -> [FilePath]
    -> Either StoreError StoredBook
assemble book table own seen rollback left = do
    let
        tips = maybe Map.empty (manifestTips . fst) own
        tipProblems =
            [ problem
            | (t, d) <- Map.toList tips
            , problem <- case Map.lookup t table of
                Nothing -> [TipMissing t]
                Just stored -> [TipDigestMismatch t | stxDigest stored /= d]
            ]
        covered = ancestors table (Map.keysSet tips)
        countProblems =
            [ CountMismatch expected (Set.size covered)
            | Just (m, _) <- [own]
            , let
                expected = manifestTxCount m
            , expected /= Set.size covered
            ]
        -- 末端が欠けていれば、その親は分からない。照会のため、最初の Tx からつながるものをすべて読む（更新は拒否する）
        tipMissing = any (`Map.notMember` table) (Map.keys tips)
        pending =
            descendants
                table
                (Map.keysSet tips `Set.intersection` Map.keysSet table)
                covered
                (null own || tipMissing)
        canonical = Map.restrictKeys table (covered <> pending)
        unreachable = Map.keys (Map.withoutKeys table (covered <> pending))
        parentProblems =
            [ ParentDigestMismatch (key t) p
            | t <- Map.elems canonical
            , (p, d) <- Map.toList (bodyParents (stxBody t))
            , Just parent <- [Map.lookup p table]
            , stxDigest parent /= d
            ]
        -- 抹消を宣言した値の欠落は正常、宣言していない欠落は Error（CHK-INT-04）
        valueProblems =
            [ ValueMissing (key t) n
            | t <- Map.elems canonical
            , not (Set.null (stxErased t))
            , n <- Set.toList (stxErased t `Set.difference` Map.findWithDefault Set.empty (key t) declared)
            ]
        declared = declaredValues (bodyEvents . stxBody <$> table)
        key = txId . bodyHeader . stxBody
        report =
            LoadReport
                (tipProblems <> countProblems <> parentProblems <> valueProblems)
                (Set.toAscList pending)
                unreachable
                rollback
                left
                False
                False
    if Map.null canonical
        then
            pure (StoredBook (Just book) canonical Nothing emptyBookState own seen report [] Unobserved)
        else do
            let
                headers = map (bodyHeader . stxBody) (Map.elems canonical)
            lineage <- first StoreLineage (linearize headers)
            let
                excluded = excludedTxs (lineageOrder lineage)
            shown <- first (Unreadable "") (concealDeclared excluded canonical)
            let
                replay state h
                    | txId h `Set.member` excluded = recordExcluded state h
                    | otherwise = case Map.lookup (txId h) shown of
                        Nothing -> replayTransaction h [] state
                        Just stored -> do
                            ancestor <- ancestorState state h
                            unless
                                (isMembershipAuthorized (bookMembership ancestor) (authoredTx (stxBody stored)))
                                (Left MembershipTxRejected)
                            validateActorForLoad ancestor stored
                            replayTransaction h (bodyEvents (stxBody stored)) state
                -- 外した Tx の、権限を取り上げる変更は残る。残す系列を混ぜず、書いた端末が見ていた帳簿で確かめる
                recordExcluded state h = do
                    let
                        events = eventsOf h
                    unless (null [() | MembershipEvent _ <- events]) do
                        ancestor <- replayedAncestors h
                        for_ (Map.lookup (txId h) shown) \stored ->
                            unless
                                (isMembershipAuthorized (bookMembership ancestor) (authoredTx (stxBody stored)))
                                (Left MembershipTxRejected)
                    pure (recordExcludedTransaction h events state)
                -- 分岐していないときは再生中の状態がそのまま祖先。
                -- 分岐しているときは、親からたどれる Tx だけを再生し直す
                -- （別の系列の利用者の変更で判定しないため）。
                ancestorState state h
                    | not (isDiverged lineage) = Right state
                    | otherwise = replayedAncestors h
                replayedAncestors h =
                    replayHistory
                        [ (ancestorHeader, eventsOf ancestorHeader)
                        | ancestorHeader <- lineageOrder lineage
                        , txId ancestorHeader `Set.member` ancestorsOf h
                        ]
                ancestorsOf h = go Set.empty (txParents (txLink h))
                    where
                        go visited [] = visited
                        go visited (t : rest)
                            | t `Set.member` visited = go visited rest
                            | otherwise = case Map.lookup t canonical of
                                Nothing -> go (Set.insert t visited) rest
                                Just stored ->
                                    go
                                        (Set.insert t visited)
                                        (txParents (txLink (bodyHeader (stxBody stored))) <> rest)
                eventsOf h = maybe [] (bodyEvents . stxBody) (Map.lookup (txId h) shown)
            state <- first StoreReplay (foldM replay emptyBookState (lineageOrder lineage))
            pure (StoredBook (Just book) shown (Just lineage) state own seen report [] Unobserved)


{- | 本人確認を祖先の登録簿で確かめる（6.25.4）。

正本に既にある Tx でも、承認の改変・移し替え・停止後の承認は読込で拒否する。
-}
validateActorForLoad :: BookState -> StoredTx -> Either TransactionError ()
validateActorForLoad state stored =
    either
        (const (Left ActorTxRejected))
        Right
        (validateActorTx state (challengeValue stored) (stxBody stored))
