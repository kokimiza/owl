-- | 届いた仕訳の記録の、やり直し（eyrie の設計書 8.4「同じ取引の二重の記帳」）。
module Domain.Book.Step.Entry
    ( redecideEntry
    , isSameReversal
    )
where

import Domain.Book (BookCommand (..), BookError, decideReceived)
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Book.Step.Contract
import Domain.Book.Step.Management
import Domain.Event
import Domain.Ledger.Journal
import Domain.Management (inheritedTags)
import Domain.Redaction.Concealment (isSameButForWording)


{- | 記録したときの判断をやり直す。まだ対応していない由来なら 'Nothing'。@knew@ は、その範囲の今の値を知っていたか。

@following@ は、同じ記録の中でそれに続くイベント。
-}
redecideEntry
    :: (Cell -> Bool)
    -> JournalEvent
    -> [DomainEvent]
    -> LedgerState
    -> Maybe (BookState -> Either [BookError] [DomainEvent])
redecideEntry knew event following ledger = case event of
    JournalDrafted entry -> case origin entry of
        Manual _ -> write (entered entry)
        OpeningBalance _ -> write (entered entry)
        -- 配賦の基準値と出典を記録から検証できるまで、転記キーが正しくても採用しない。
        FromAllocation _ _ -> Nothing
        FromRecurrence occurrence -> Just (redecideRecurrence knew entry occurrence)
        ScheduledReversalOf original -> Just (redecideScheduledReversal knew entry original)
        FromSchedule i item -> Just (redecideScheduled knew entry i item following)
        -- 訂正の取消は、判断の確定と一緒に決める。ここに残るのは、判断のない訂正だけ
        ReversalOf target reason
            | not isCorrection -> write (Reverse target (entryId entry) (accountingDate entry) reason)
        _ -> Nothing
    JournalDraftEdited entry -> findEntry (entryId entry) ledger >>= write . (`editsBetween` entry)
    JournalDraftDiscarded i -> write (DiscardDraft i)
    JournalPosted i _ -> write (Post i [])
    EntriesDistinguished {} -> Nothing
    where
        write = Just . decideReceived . WriteJournal
        isCorrection =
            not (null [() | JournalEvent (JournalDrafted e) <- following, CorrectionOf {} <- [origin e]])
        -- 転記キーは、何の・いつの分かが決まる仕訳だけが持つ。手入力の仕訳がほかの仕訳の鍵をふさがないようにする
        entered entry = CreateDraft (entryId entry) (draftInputOf entry) {diPostingKey = Nothing}


{- | やり直した取消と、記録された取消が、元の明細から引き継いだ割当のほかは同じか（J9）。

割当は、元の明細が一度でも持ったものならよい。並行した付け替えを知らない人の取消を断らないためである。
-}
isSameReversal :: BookState -> DomainEvent -> DomainEvent -> Bool
isSameReversal book (JournalEvent (JournalDrafted again)) (JournalEvent (JournalDrafted recorded))
    | ReversalOf target reason <- origin again
    , Just original <- findEntry target (bookLedger book) =
        either (const False) (isSameButForWording recorded) $
            reverseEntry
                (inheritedTags (bookManagement book) original recorded)
                (entryId again)
                (accountingDate again)
                reason
                original
isSameReversal _ _ _ = False
