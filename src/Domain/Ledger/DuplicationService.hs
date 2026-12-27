{- | 二重の記帳の疑いを判断するドメインサービス（設計書 6.8.3、FR-JNL-013）。

同じ日付・科目・補助科目・取引先・金額の仕訳は、二重の記帳のことも、別の取引のこともある。機械には決められないので、
疑いを示し、利用者が片方を取り消すか、別の取引だと確かめるまで残す。
-}
module Domain.Ledger.DuplicationService
    ( findPossibleDuplicates
    , distinguishEntries
    , validateDistinction
    )
where

import Data.List (tails)
import Data.List.NonEmpty (nonEmpty)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry
import Domain.Shared.Reason (Reason)


{- | 渡した有効な仕訳のうち、二重の記帳の疑いが残るもの。同じ内容ごとにまとめる。
償却や定期取引のように、何の・いつの分かが決まる仕訳どうしは疑わない。
-}
findPossibleDuplicates :: LedgerState -> [JournalEntry] -> [[EntryId]]
findPossibleDuplicates ledger entries =
    [ map entryId inQuestion
    | same <- Map.elems (Map.fromListWith (flip (<>)) [(entryEffect e, [e]) | e <- entries])
    , any isEntered same
    , let
        inQuestion = [e | e <- same, any (isSuspected e) same]
    , not (null inQuestion)
    ]
    where
        isSuspected a b =
            entryId a /= entryId b
                && (isEntered a || isEntered b)
                && not (isDistinguished ledger (entryId a) (entryId b))


-- | 受け取った「別の取引だ」という確認の検証。片方が並行して取り消されていても、確かめた事実は残す。
validateDistinction :: LedgerState -> EntryId -> EntryId -> [JournalError]
validateDistinction ledger a b = case (findEntry a ledger, findEntry b ledger) of
    (Nothing, _) -> [EntryNotFound a]
    (_, Nothing) -> [EntryNotFound b]
    (Just x, Just y)
        | a == b || not (all isRecorded [x, y]) || not (hasSameEffect x y) -> [NotPossibleDuplicates [a, b]]
        | isDistinguished ledger a b -> [AlreadyDistinguished [a, b]]
        | otherwise -> []
    where
        isRecorded e = entryStatus e == Posted && entryKind e /= Reversal


-- | 重なって見える仕訳を、別の取引だと確かめる。すでに確かめた組は記録し直さない。
distinguishEntries
    :: LedgerState -> [JournalEntry] -> Reason -> Either [JournalError] [JournalEvent]
distinguishEntries ledger entries reason
    | null pairs || not (all overlapping pairs) = Left [NotPossibleDuplicates ids]
    | null events = Left [AlreadyDistinguished ids]
    | otherwise = Right events
    where
        ids = map entryId entries
        pairs = [(a, b) | a : rest <- tails entries, b <- rest]
        overlapping (a, b) = entryId a /= entryId b && isActive a && isActive b && hasSameEffect a b
        events =
            [ EntriesDistinguished (entryId a) others reason
            | a : rest <- tails entries
            , Just others <-
                [nonEmpty [entryId b | b <- rest, not (isDistinguished ledger (entryId a) (entryId b))]]
            ]
