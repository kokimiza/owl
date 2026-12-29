{- | 抹消の宣言の後で、実体（原本のファイル・記録した値）を消してよいか（設計書 9.15.4）。

宣言した時点で、値と原本は使えなくなる。実体は、有効な端末のすべてが宣言を受け取ったと確かめるまで残す。
宣言を知らずに記録した保存義務が後から届いたとき、消した後では戻せないためである。待たずに消す方法は作らない。
届かない端末は、失効させれば待たなくなる。

宣言を受け取った端末は、その後の記録で必ず宣言を祖先に持つ。すべての端末が受け取り、その記録がこの端末に
そろっていれば、宣言と並行する記録はもう増えない。帳簿の記載事項ではない控えは、保存期間の条件がないので待たない。
-}
module Domain.Book.Erasure
    ( DeclaredErasure (..)
    , ErasureTarget (..)
    , ErasureHold (..)
    , declaredErasures
    , erasureHolds
    , refusedErasures
    )
where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing, listToMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Context (redactionContext)
import Domain.Book.RedactionScope (describedEvidence, latestConcurrentDay)
import Domain.Book.State (BookState, bookMembership)
import Domain.Book.Transaction
import Domain.Book.TxHistory (TxHistory, ancestorsOf)
import Domain.Event (DomainEvent (..))
import Domain.Membership (Member (..), PeerId, findAllMembers)
import Domain.Redaction
import Domain.Shared.Id (Id, Kind (KEvidence, KTx))


-- | 宣言した抹消の対象。
data ErasureTarget
    = ErasesOriginal (Id 'KEvidence)
    | -- | 帳簿の記載事項の値（控えは待たないので含まない）
      ErasesValues (NonEmpty RedactedValue)
    deriving stock (Eq, Show)


-- | 効いている宣言。
data DeclaredErasure = DeclaredErasure {
    erasureTx :: Id 'KTx
    , erasureTarget :: ErasureTarget
    , erasureDay :: Day
    -- ^ 保存義務を評価した日。確かめ直すときも同じ日で評価し、どの端末でも同じ答えにする
    }
    deriving stock (Eq, Show)


-- | 実体をまだ消せない理由。
data ErasureHold
    = -- | 宣言を受け取ったと確かめられない端末
      AwaitsDevices (NonEmpty PeerId)
    | -- | 原本抹消証明を受け取り、検証したことを確かめられない端末
      AwaitsErasureSeal (NonEmpty PeerId)
    | -- | 分岐した記録がまとまっていない
      BranchesRemain
    | -- | 今の記録では、保存しなければならない
      MustBeKept (NonEmpty RedactionError)
    deriving stock (Eq, Show)


-- | 待って消す宣言。解決で外した Tx の宣言は効かない。
declaredErasures :: TxHistory -> [DeclaredErasure]
declaredErasures history =
    [ DeclaredErasure (txId header) target day
    | (header, events) <- history
    , txId header `Set.notMember` excluded
    , RedactionEvent event <- events
    , Just (target, day) <- [waiting event]
    ]
    where
        excluded = excludedTxs (map fst history)
        waiting = \case
            OriginalRedacted e _ _ day _ -> Just (ErasesOriginal e, day)
            ValuesRedacted values _ day -> (,day) . ErasesValues <$> nonEmpty (NE.filter isBookEntry values)
        isBookEntry value = redactedBasis value /= NotBookEntry


{- | 実体を消せない理由（なければ消してよい）。@witnessed@ は、端末ごとに、その端末が署名した最新の目録の末端。
末端の記録がこの端末にそろっていない端末は、宣言を知らない記録をまだ持っているかもしれないので、受け取ったとみなさない。
-}
erasureHolds
    :: PeerId
    -> Map PeerId (Set (Id 'KTx))
    -> TxHistory
    -> Bool
    -> BookState
    -> DeclaredErasure
    -> [ErasureHold]
erasureHolds self witnessed history branched state erasure =
    [AwaitsDevices peers | Just peers <- [nonEmpty awaited]]
        <> [BranchesRemain | branched]
        <> [MustBeKept problems | Just problems <- [nonEmpty (keptReasons history state erasure)]]
    where
        known = Set.fromList [txId header | (header, _) <- history]
        awaited =
            [ memberPeer member
            | member <- findAllMembers (bookMembership state)
            , isNothing (memberRevokedAt member)
            , memberPeer member /= self
            , not (maybe False hasReceived (Map.lookup (memberPeer member) witnessed))
            ]
        hasReceived tips =
            tips `Set.isSubsetOf` known
                && any (\tip -> erasureTx erasure `Set.member` ancestorsOf history tip) tips


-- | 今の記録で宣言を評価し直したときの、断る理由。宣言と並行して値を使った記録の日も数える。
keptReasons :: TxHistory -> BookState -> DeclaredErasure -> [RedactionError]
keptReasons history state erasure = case erasureTarget erasure of
    ErasesOriginal e -> keptOriginal context day e
    ErasesValues values -> foldMap (keptValue context day . current) values
    where
        context = redactionContext state
        day = erasureDay erasure
        eventsOf = Map.fromList [(txId header, events) | (header, events) <- history]
        current value =
            RedactableValue {
                valueTx = redactedTx value
                , valueSlot = redactedSlot value
                , valueEvent = redactedEvent value
                , valueField = redactedField value
                , valueLastDay = maybe id max (used =<< event) (redactedLastDay value)
                , valueEvidence = foldMap describedEvidence event
                }
            where
                event = listToMaybe (drop (redactedEvent value) (Map.findWithDefault [] (redactedTx value) eventsOf))
        used = latestConcurrentDay history (erasureTx erasure)


{- | 統合すると成り立たなくなる宣言（MG3）。先に届いていれば断っていた記録が、並行していたもの。
宣言した系列だけでも成り立たないもの（宣言の後で記録したもの）は、統合が起こしたことではないので含まない。
-}
refusedErasures
    :: [(TxHistory, BookState)]
    -- ^ 系列ごとの、末端までの履歴と帳簿
    -> TxHistory
    -> BookState
    -> [Id 'KTx]
refusedErasures branches history merged =
    [ erasureTx erasure
    | erasure <- declaredErasures history
    , -- すべての系列にある宣言は、並行していない
    not (all (declares erasure) holding)
    , not (null (keptReasons history merged erasure))
    , and
        [null (keptReasons own state erasure) | branch@(_, own, state) <- holding, declares erasure branch]
    ]
    where
        holding = [(Set.fromList (map (txId . fst) own), own, state) | (own, state) <- branches]
        declares erasure (txs, _, _) = erasureTx erasure `Set.member` txs
