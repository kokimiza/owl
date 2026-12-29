{- | 分岐した系列の統合と競合の解決（設計書 9.3.3・9.11.7）。

統合 Tx は親の集合と統合規則の版だけから決定論的に導く。どの端末が統合しても
同じ ID・同じ内容になり、重複として一つにまとまる（FR-DST-010）。
競合がある分岐は自動で統合せず、利用者が残す系列を選んで解決 Tx を作る。
除外した Tx は正本に残り、イベントだけが適用されない。
-}
module Domain.Book.Merge
    ( MergeError (..)
    , Merged (..)
    , ConflictKind (..)
    , ConflictReport (..)
    , TrialBalanceDifference (..)
    , ResolutionStamp (..)
    , mergeRule
    , mergeTxId
    , mergeBranches
    , conflictReport
    , resolveBranches
    , newErrors
    , quietRoundsFor
    , mergeWaitMicrosFor
    )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book.Erasure (refusedErasures)
import Domain.Book.Merge.Conflict
import Domain.Book.Merge.Identity
import Domain.Book.Merge.TrialBalance
import Domain.Book.Merge.Turn
import Domain.Book.Merge.Verification
import Domain.Book.Replay (TransactionError)
import Domain.Book.Settings (BookId)
import Domain.Book.State (BookState)
import Domain.Book.Transaction
import Domain.Book.TxHistory
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Check (CheckResult)
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Reason (mkReason, reasonToText)


data MergeError
    = MergeLineage [LineageError]
    | NothingToMerge
    | UnknownLocalTip (Id 'KTx)
    | -- | MG1：どれか二つの系列が、並行する Tx で言及した記録
      SameRecords (NonEmpty UUID)
    | -- | MG2：帳簿全体に効く記録を含む、すべての系列に共通ではない Tx
      BookWideChange (NonEmpty (Id 'KTx))
    | -- | MG3：統合した帳簿で新しく生じた Error
      MergedBookInvalid [CheckResult]
    | -- | MG3：並行した記録と合わせると、成り立たなくなる抹消の宣言（9.15.4）
      ErasureRefused (NonEmpty (Id 'KTx))
    | MergeReplayFailed TransactionError
    | EmptyResolveReason
    | -- | 承認必須の方針で、承認なしに解決しようとした（6.25.5）
      ResolveApprovalRequired
    deriving stock (Eq, Show)


-- | 追記する統合 Tx（または解決 Tx）と、その後の状態。
data Merged = Merged {
    mergedTx :: TxHeader
    , mergedState :: BookState
    }
    deriving stock (Eq, Show)


data ConflictKind
    = ConflictSameRecords (NonEmpty UUID)
    | ConflictBookWide (NonEmpty (Id 'KTx))
    | ConflictInvalid [CheckResult]
    | ConflictErasure (NonEmpty (Id 'KTx))
    deriving stock (Eq, Show)


-- | 競合の確認（FR-DST-008）。末端・競合の種類・系列ごとの Tx・試算表の差。
data ConflictReport = ConflictReport {
    conflictTips :: NonEmpty (Id 'KTx)
    , conflictKinds :: [ConflictKind]
    , conflictBranches :: [(Id 'KTx, [Id 'KTx])]
    , conflictTrialBalance :: [TrialBalanceDifference]
    }
    deriving stock (Eq, Show)


-- | 解決 Tx の身元。解決は利用者の判断なので、統合 Tx と違って主体と日時を持つ。
data ResolutionStamp = ResolutionStamp {
    resolutionTx :: Id 'KTx
    , resolvedBy :: Actor
    , resolvedAt :: UTCTime
    }
    deriving stock (Eq, Show)


{- | 競合（MG1〜MG3）がない分岐を統合する。親は Tx ID 順、先頭の親の系列を土台に、
残りを親子関係を満たす順（同順位は Tx ID 順）に並べる（9.3.3）。
@local@ は統合を実行する端末の末端で、内容には影響しない。
-}
mergeBranches :: Id 'KTx -> Map (Id 'KTx) TxDigest -> TxHistory -> Either MergeError Merged
mergeBranches local digests txs = do
    (lineage, tips) <- diverged local txs
    let
        parents@(base :| _) = NE.sort tips
        branches = divergedBranches txs tips
    traverse_ (Left . SameRecords) (nonEmpty (Set.toAscList (sharedRecords txs branches)))
    traverse_ (Left . BookWideChange) (nonEmpty (Set.toAscList (bookWideTxs txs lineage branches)))
    book <- bookOf txs base
    let
        ordered = inOrder lineage txs
        order = sortByParents txs (unionOfAncestors txs parents `Set.difference` ancestorsOf txs base)
        digestOf p@(Id u) = Map.findWithDefault (sha256Text (UUID.toText u)) p digests
        header =
            TxHeader {
                txBook = book
                , txId = mergeTxId [(p, digestOf p) | p <- toList parents]
                , txLink = Merges parents order
                , txActor = System mergeRule
                , txRecordedAt = UTCTime (fromGregorian 1970 1 1) 0
                }
    merged <- appended header txs
    branchStates <- first unreadable (traverse (replayUpTo txs) (toList tips))
    traverse_
        (Left . ErasureRefused)
        (nonEmpty (refusedErasures (branchBooks ordered tips branchStates) ordered merged))
    case newErrors branchStates merged of
        [] -> Right (Merged header merged)
        errors -> Left (MergedBookInvalid errors)


-- | 競合の内容を確認する（FR-DST-008）。分岐していなければ 'NothingToMerge'。
conflictReport :: TxHistory -> Either MergeError ConflictReport
conflictReport txs = do
    lineage <- first unreadable (lineageOf txs)
    unless (isDiverged lineage) (Left NothingToMerge)
    let
        tips = lineageTips lineage
        branches = divergedBranches txs tips
        -- 系列を再生できないときは、試算表の差も統合後の検証も出さない
        states = either (const []) id (traverse (\tip -> (tip,) <$> replayUpTo txs tip) (toList tips))
        ordered = inOrder lineage txs
        whole = [merged | Right merged <- [replay txs], not (null states)]
        invalid = foldMap (newErrors (map snd states)) whole
        refused = foldMap (refusedErasures (branchBooks ordered tips (map snd states)) ordered) whole
    pure
        ConflictReport {
            conflictTips = tips
            , conflictKinds =
                foldMap (pure . ConflictSameRecords) (nonEmpty (Set.toAscList (sharedRecords txs branches)))
                    <> foldMap (pure . ConflictBookWide) (nonEmpty (Set.toAscList (bookWideTxs txs lineage branches)))
                    <> [ConflictInvalid invalid | not (null invalid)]
                    <> foldMap (pure . ConflictErasure) (nonEmpty refused)
            , conflictBranches = [(branchTip b, Set.toAscList (branchTxs b)) | b <- branches]
            , conflictTrialBalance = trialBalanceDifferences states
            }


{- | 競合のある分岐を、残す系列（@keep@）を選んで解決する（9.11.7）。
除外する系列の Tx は正本に残り、理由とともに解決 Tx に記録する。
-}
resolveBranches :: ResolutionStamp -> Id 'KTx -> Text -> TxHistory -> Either MergeError Merged
resolveBranches stamp keep given txs = do
    reason <- first (const EmptyResolveReason) (mkReason given)
    (_, tips) <- diverged keep txs
    book <- bookOf txs keep
    let
        excluded = sortByParents txs (unionOfAncestors txs tips `Set.difference` ancestorsOf txs keep)
        -- 先頭の親は残す系列の末端にし、再生の土台を残す系列に置く。土台のほかに再生する Tx はない
        parents = keep :| NE.filter (/= keep) (NE.sort tips)
        header =
            TxHeader {
                txBook = book
                , txId = resolutionTx stamp
                , txLink = Resolves parents [] excluded (reasonToText reason)
                , txActor = resolvedBy stamp
                , txRecordedAt = resolvedAt stamp
                }
    Merged header <$> appended header txs


-- | 親が先に並ぶ履歴。
inOrder :: Lineage -> TxHistory -> TxHistory
inOrder lineage txs = [(h, events) | h <- lineageOrder lineage, Just events <- [Map.lookup (txId h) byId]]
    where
        byId = Map.fromList [(txId h, events) | (h, events) <- txs]


-- | 系列ごとの、末端までの履歴と帳簿。
branchBooks :: TxHistory -> NonEmpty (Id 'KTx) -> [BookState] -> [(TxHistory, BookState)]
branchBooks txs tips = zip [filter ((`Set.member` ancestorsOf txs tip) . txId . fst) txs | tip <- toList tips]


diverged :: Id 'KTx -> TxHistory -> Either MergeError (Lineage, NonEmpty (Id 'KTx))
diverged local txs = do
    lineage <- first unreadable (lineageOf txs)
    unless (isDiverged lineage) (Left NothingToMerge)
    unless (local `elem` lineageTips lineage) (Left (UnknownLocalTip local))
    pure (lineage, lineageTips lineage)


bookOf :: TxHistory -> Id 'KTx -> Either MergeError BookId
bookOf txs tip = maybe (Left (UnknownLocalTip tip)) Right (lookup tip [(txId h, txBook h) | (h, _) <- txs])


-- | イベントを持たない Tx を足した帳簿。
appended :: TxHeader -> TxHistory -> Either MergeError BookState
appended header txs = first unreadable (replay (txs <> [(header, [])]))


unreadable :: HistoryError -> MergeError
unreadable = \case
    BrokenLineage errors -> MergeLineage errors
    ReplayFailed err -> MergeReplayFailed err
