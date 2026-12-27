{- | 仕訳のコマンド処理（設計書 6.8）。

ここではコマンドをエンティティのメソッドとドメインサービスに振り分けるだけで、業務規則を持たない。
規則の置き場所：仕訳自身で判断できるもの → "Domain.Ledger.JournalEntry"、
他の集約を読む必要があるもの → "Domain.Ledger.PostingService"。
-}
module Domain.Ledger.Journal
    ( module Domain.Ledger.JournalEntry
    , module Domain.Ledger.PostingService
    , findPossibleDuplicates
    , validateDistinction
    , JournalCommand (..)
    , decide
    , editsBetween
    , draftInputOf
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Ledger.DuplicationService
import Domain.Ledger.JournalEntry
import Domain.Ledger.PostingService
import Domain.Shared.Reason


data JournalCommand
    = CreateDraft EntryId DraftInput
    | AddLine EntryId LineInput
    | EditLine EntryId Int LineInput
    | RemoveLine EntryId Int
    | EditHeader EntryId Day Text
    | DiscardDraft EntryId
    | -- | 重なって見える仕訳を挙げるときは、別の取引だと言える理由を付ける
      Post EntryId [(EntryId, Reason)]
    | -- | 日付と明細が同じ仕訳どうしを、別の取引だと確かめる（FR-JNL-013）
      Distinguish [EntryId] Reason
    | Reverse EntryId EntryId Day Reason
    | -- | 差額修正を作って転記する。由来は 'AdjustmentOf'（K5）
      Adjust EntryId DraftInput
    | -- | グループの各仕訳の反対仕訳の識別子（'correctionGroup' の順）、訂正仕訳の識別子、訂正仕訳。由来は 'CorrectionOf'（K2）
      Correct [EntryId] EntryId DraftInput
    deriving stock (Data, Eq, Generic, Show)


decide :: PostingContext -> JournalCommand -> LedgerState -> Either [JournalError] [JournalEvent]
decide ctx cmd ledger = case cmd of
    CreateDraft i di -> do
        validateUnusedId i
        e <- createDraftEntry i di
        pure [JournalDrafted e]
    AddLine i li -> editDraft i (addLine li)
    EditLine i n li -> editDraft i (editLine n li)
    RemoveLine i n -> editDraft i (removeLine n)
    EditHeader i d t -> editDraft i (editHeader d t)
    DiscardDraft i -> [JournalDraftDiscarded i] <$ (findExisting i >>= validateDraft)
    Post i acks -> do
        e <- findExisting i >>= validateDraft
        validateNone (validatePosting ctx ledger e (map fst acks))
        pure
            ( postedBy ctx e
                : [ EntriesDistinguished i (other :| []) why
                  | (other, why) <- acks
                  , Just x <- [findEntry other ledger]
                  , isActive x
                  , hasSameEffect x e
                  ]
            )
    Distinguish entries why -> do
        found <- traverse findExisting entries
        distinguishEntries ledger found why
    Reverse t new d r -> do
        rev <- findExisting t >>= reverseEntry new d r
        validateUnusedId new
        [JournalDrafted rev, postedBy ctx rev]
            <$ validateNone
                ( validateNoActiveAdjustments ledger t
                    <> validateNoScheduledReversal ledger t
                    <> validateNoActiveClearings ctx t
                    <> validatePosting ctx ledger rev []
                )
    Adjust new di -> do
        root <- case diOrigin di of
            AdjustmentOf t _ -> Right t
            _ -> Left [OriginKindMismatch]
        _ <- findExisting root >>= validateAmendable
        validateUnusedId new
        entry <- createAmendment new di
        [JournalDrafted entry, postedBy ctx entry] <$ validateNone (validatePosting ctx ledger entry [])
    Correct reversalIds new di -> do
        (root, r) <- case diOrigin di of
            CorrectionOf t r _ -> Right (t, r)
            _ -> Left [OriginKindMismatch]
        _ <- findExisting root >>= validateAmendable
        let
            group = correctionGroup root ledger
        if length reversalIds == length group then Right () else Left [CorrectionGroupMismatch group]
        traverse_ validateUnusedId (new : reversalIds)
        validateDistinct (new : reversalIds)
        members <- traverse findExisting group
        reversals <- sequence [reverseEntry i (diDate di) r m | (i, m) <- zip reversalIds members]
        entry <- createAmendment new di
        let
            reversalEvents = concat [[JournalDrafted x, postedBy ctx x] | x <- reversals]
            staged = foldl' applyEvent ledger reversalEvents
        (reversalEvents <> [JournalDrafted entry, postedBy ctx entry])
            <$ validateNone
                ( concatMap (validateNoActiveClearings ctx) group
                    <> concatMap (validateNoScheduledReversal ledger) group
                    <> concat [validatePosting ctx ledger x [] | x <- reversals]
                    <> validatePosting ctx staged entry []
                    <> [NoEffectiveChange | netEffect members == netEffect [entry]]
                )
    where
        findExisting i = maybe (Left [EntryNotFound i]) Right (findEntry i ledger)
        validateUnusedId i = maybe (Right ()) (const (Left [DuplicateEntryId i])) (findEntry i ledger)
        editDraft i f = pure . JournalDraftEdited <$> (findExisting i >>= f)
        validateNone errs = if null errs then Right () else Left errs
        validateDistinct ids = case [i | (n, i) <- zip [0 :: Int ..] ids, i `elem` take n ids] of
            [] -> Right ()
            i : _ -> Left [DuplicateEntryId i]


{- | 下書きを編集する前と後から求めた、編集の操作。一つの記録は一つの操作なので、違う所が二つ以上あれば、
どの操作とも一致しない。
-}
editsBetween :: JournalEntry -> JournalEntry -> JournalCommand
editsBetween before after = case (removed, changed) of
    (n : _, _) -> RemoveLine i n
    (_, (n, line) : _)
        | n `elem` map lineNo (journalLines before) -> EditLine i n line
        | otherwise -> AddLine i line
    _ -> EditHeader i (accountingDate after) (description after)
    where
        i = entryId before
        removed = [n | n <- map lineNo (journalLines before), n `notElem` map lineNo (journalLines after)]
        changed = [(lineNo l, lineInputOf l) | l <- journalLines after, l `notElem` journalLines before]


postedBy :: PostingContext -> JournalEntry -> JournalEvent
postedBy ctx e =
    JournalPosted
        (entryId e)
        (Map.fromList [(i, policyOfDecision ctx i) | i <- originDecisions (origin e)])


-- | 下書きを作った入力。
draftInputOf :: JournalEntry -> DraftInput
draftInputOf e =
    DraftInput {
        diKind = entryKind e
        , diDate = accountingDate e
        , diDescription = description e
        , diLines = map lineInputOf (journalLines e)
        , diOrigin = origin e
        , diPostingKey = postingKey e
        , diReversal = reversalPlan e
        }


lineInputOf :: JournalLine -> LineInput
lineInputOf l =
    LineInput {
        liAccount = lineAccount l
        , liSubaccount = lineSubaccount l
        , liSide = lineSide l
        , liAmount = lineAmount l
        , liCounterparty = lineCounterparty l
        , liDueDate = lineDueDate l
        , liMemo = lineMemo l
        , liResource = lineResource l
        , liTags = lineTags l
        }
