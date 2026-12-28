{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

-- | 仕訳帳の状態・イベントと、その中の検索。
module Domain.Ledger.JournalEntry.State
    ( LedgerState
    , emptyLedger
    , findEntry
    , findLineById
    , findActiveEntries
    , findActiveEntriesOn
    , findActiveEntriesByKey
    , isActiveOn
    , findEntriesActiveOn
    , findPostedEntries
    , findAllEntryIds
    , findDraftEntries
    , withoutPostings
    , deriveNetByAccount
    , JournalEvent (..)
    , applyEvent
    , adoptWording
    , isDistinguished
    , activeAdjustments
    , correctionGroup
    , standingEntries
    , scheduledReversals
    , correctedBy
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId)
import Domain.Ledger.JournalEntry.Entry
import Domain.Ledger.JournalEntry.Line
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)


-- 台帳 ----------------------------------------------------------------------

data LedgerState = LedgerState {
    entriesById :: !(Map EntryId JournalEntry)
    , distinctions :: !(Map (EntryId, EntryId) Reason)
    -- ^ 重なって見えるが別の取引だと確かめた仕訳の組と、その理由（6.8.3）。組は識別子の順
    , activeByDay :: !(Map Day (Set EntryId))
    -- ^ 会計上の効果を持つ仕訳を、会計日から引く。'entriesById' から決まる
    , activeByKey :: !(Map PostingKey (Set EntryId))
    -- ^ 同じく、転記キーから引く
    }
    deriving stock (Data, Eq, Generic, Show)


emptyLedger :: LedgerState
emptyLedger = LedgerState Map.empty Map.empty Map.empty Map.empty


-- | 仕訳を加える・替える・除く唯一の入口。会計日と転記キーの索引を、いつも一緒に替える。
alterEntry :: (Maybe JournalEntry -> Maybe JournalEntry) -> EntryId -> LedgerState -> LedgerState
alterEntry change i ledger =
    ledger {
        entriesById = Map.alter (const new) i (entriesById ledger)
        , activeByDay = moved (pure . accountingDate) (activeByDay ledger)
        , activeByKey = moved postingKey (activeByKey ledger)
        }
    where
        old = Map.lookup i (entriesById ledger)
        new = change old
        moved :: Ord k => (JournalEntry -> Maybe k) -> Map k (Set EntryId) -> Map k (Set EntryId)
        moved keyOf index
            | from == to = index
            | otherwise = maybe id enter to (maybe index (`leave` index) from)
            where
                from = place old
                to = place new
                place entry = entry >>= \e -> if isActive e then keyOf e else Nothing
        enter :: Ord k => k -> Map k (Set EntryId) -> Map k (Set EntryId)
        enter k = Map.insertWith Set.union k (Set.singleton i)
        leave :: Ord k => k -> Map k (Set EntryId) -> Map k (Set EntryId)
        leave = Map.update \ids -> let rest = Set.delete i ids in if Set.null rest then Nothing else Just rest


putEntry :: JournalEntry -> LedgerState -> LedgerState
putEntry e = alterEntry (const (Just e)) (entryId e)


findEntry :: EntryId -> LedgerState -> Maybe JournalEntry
findEntry i = Map.lookup i . entriesById


findLineById :: LineId -> LedgerState -> Maybe (JournalEntry, JournalLine)
findLineById (LineId i n) l = do
    e <- findEntry i l
    ln <- findLine n e
    pure (e, ln)


findActiveEntries :: LedgerState -> [JournalEntry]
findActiveEntries LedgerState {entriesById = m} = filter isActive (Map.elems m)


-- | その会計日の、会計上の効果を持つ仕訳（識別子順）。
findActiveEntriesOn :: Day -> LedgerState -> [JournalEntry]
findActiveEntriesOn day ledger = indexed (Map.lookup day (activeByDay ledger)) ledger


-- | その転記キーの、会計上の効果を持つ仕訳（識別子順）。
findActiveEntriesByKey :: PostingKey -> LedgerState -> [JournalEntry]
findActiveEntriesByKey key ledger = indexed (Map.lookup key (activeByKey ledger)) ledger


indexed :: Maybe (Set EntryId) -> LedgerState -> [JournalEntry]
indexed ids ledger = mapMaybe (`findEntry` ledger) (foldMap Set.toAscList ids)


{- | @day@ の時点で会計上の効果を持っていた仕訳か（FR-HIS-012）。後日取り消された仕訳も、
取消（反対仕訳の会計日）より前の時点では効果を持つ。今の時点の判定は 'isActive'。
-}
isActiveOn :: LedgerState -> Day -> JournalEntry -> Bool
isActiveOn ledger day e =
    entryStatus e == Posted
        && entryKind e /= Reversal
        && accountingDate e <= day
        && maybe True ((> day) . accountingDate) (reversedBy e >>= (`findEntry` ledger))


findEntriesActiveOn :: Day -> LedgerState -> [JournalEntry]
findEntriesActiveOn day ledger = filter (isActiveOn ledger day) (findPostedEntries ledger)


-- | 下書きと確定仕訳の識別子（仕訳の中身をたどらない）。
findAllEntryIds :: LedgerState -> [EntryId]
findAllEntryIds LedgerState {entriesById = m} = Map.keys m


findPostedEntries :: LedgerState -> [JournalEntry]
findPostedEntries LedgerState {entriesById = m} = filter ((== Posted) . entryStatus) (Map.elems m)


findDraftEntries :: LedgerState -> [JournalEntry]
findDraftEntries LedgerState {entriesById = m} = filter ((== Draft) . entryStatus) (Map.elems m)


{- | その仕訳が確定していないものとして見た仕訳帳。取り除いた仕訳による取消も、なかったものとする。

並行した転記を知らない人が見た残高を、求め直すのに使う。
-}
withoutPostings :: (EntryId -> Bool) -> LedgerState -> LedgerState
withoutPostings unknown ledger =
    foldl'
        (flip putEntry)
        emptyLedger {distinctions = distinctions ledger}
        (Map.mapMaybe seen (entriesById ledger))
    where
        seen e
            | unknown (entryId e) = Nothing
            | Just reversal <- reversedBy e, unknown reversal = Just e {reversedBy = Nothing}
            | otherwise = Just e


-- | 確定仕訳の科目別純増減（借方を正）。下書きは含めない（J12）。
deriveNetByAccount :: LedgerState -> Map AccountId Integer
deriveNetByAccount LedgerState {entriesById = m} =
    Map.fromListWith
        (+)
        [(lineAccount l, signedAmount l) | e <- Map.elems m, entryStatus e == Posted, l <- journalLines e]


data JournalEvent
    = JournalDrafted JournalEntry
    | JournalDraftEdited JournalEntry
    | JournalDraftDiscarded EntryId
    | -- | 確定した仕訳と、由来の判断ごとの、確定する人がその適用日に適用されると見た方針の版
      JournalPosted EntryId (Map (Id 'KDecision) (Maybe PolicyRef))
    | -- | 同じ日付・明細だが、別の取引だと確かめた仕訳（FR-JNL-013）
      EntriesDistinguished EntryId (NonEmpty EntryId) Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: LedgerState -> JournalEvent -> LedgerState
applyEvent ledger@LedgerState {entriesById = m} = \case
    JournalDrafted e -> putEntry e ledger
    JournalDraftEdited e -> putEntry e ledger
    JournalDraftDiscarded i -> alterEntry (const Nothing) i ledger
    JournalPosted i _ -> case Map.lookup i m of
        Nothing -> ledger
        Just e ->
            let
                recorded = putEntry e {entryStatus = Posted} ledger
            in
                case origin e of
                    ReversalOf t _ -> alterEntry (fmap (\x -> x {reversedBy = Just i})) t recorded
                    _ -> recorded
    EntriesDistinguished i others reason ->
        ledger {
            distinctions =
                foldl' (\ds other -> Map.insert (pairOf i other) reason ds) (distinctions ledger) others
            }


{- | 同じ仕訳を並行して記録した、もう一方の文（摘要と明細のメモ）を示す。金額などの内容と、転記・取消の状態は変えない。

両方の記録は履歴に残る。どちらの文を示すかは、届いた順によらずに、呼び出し側が決める。
-}
adoptWording :: JournalEntry -> LedgerState -> LedgerState
adoptWording other = alterEntry (fmap reworded) (entryId other)
    where
        reworded e =
            e {
                description = description other
                , lines_ = Map.unionWith (\line theirs -> line {jlMemo = jlMemo theirs}) (lines_ e) (lines_ other)
                }


pairOf :: EntryId -> EntryId -> (EntryId, EntryId)
pairOf a b = (min a b, max a b)


-- | 別の取引だと確かめた組か。
isDistinguished :: LedgerState -> EntryId -> EntryId -> Bool
isDistinguished ledger a b = Map.member (pairOf a b) (distinctions ledger)


-- | 根に対する有効な差額修正（確定済み・未取消。識別子順）。
activeAdjustments :: EntryId -> LedgerState -> [EntryId]
activeAdjustments root LedgerState {entriesById = m} =
    [ entryId e
    | e <- Map.elems m
    , isActive e
    , AdjustmentOf target _ <- [origin e]
    , target == root
    ]


-- | 訂正で取り消す仕訳：根と、その有効な差額修正（K2）。
correctionGroup :: EntryId -> LedgerState -> [EntryId]
correctionGroup root ledger = root : activeAdjustments root ledger


{- | 由来から決まる鍵（定期取引の発生回など）ごとの、会計上の効果を持つ仕訳か下書き。

取り消した仕訳は数えず、訂正した仕訳は訂正後の仕訳に置き換える。どちらも、その鍵が処理済みかを正しく示すためである。
同じ鍵に下書きと確定した仕訳があれば、確定した方を示す。
-}
standingEntries :: Ord k => (Origin -> Maybe k) -> LedgerState -> Map k JournalEntry
standingEntries keyOf ledger@LedgerState {entriesById = m} =
    Map.fromListWith
        preferPosted
        [ (key, standing)
        | e <- Map.elems m
        , Just key <- [keyOf (origin e)]
        , Just standing <- [standingOf e]
        ]
    where
        standingOf e
            | entryStatus e == Draft || isActive e = Just e
            | otherwise = correctedBy (entryId e) ledger >>= (`findEntry` ledger) >>= standingOf
        preferPosted a b = if entryStatus a == Posted then a else b


-- | 仕訳の期首の取崩し（取り消していない下書きか確定した仕訳。MG11）。
scheduledReversals :: LedgerState -> Map EntryId JournalEntry
scheduledReversals = standingEntries \case
    ScheduledReversalOf original -> Just original
    _ -> Nothing


-- | 根を訂正した仕訳 N（導出。K3）。
correctedBy :: EntryId -> LedgerState -> Maybe EntryId
correctedBy root LedgerState {entriesById = m} =
    case [ entryId e
         | e <- Map.elems m
         , entryStatus e == Posted
         , CorrectionOf target _ _ <- [origin e]
         , target == root
         ] of
        i : _ -> Just i
        [] -> Nothing
