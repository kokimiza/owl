-- | 届いた仕訳の記録の、やり直し（eyrie の設計書 8.4「同じ取引の二重の記帳」）。
module Domain.Book.Step.Entry
    ( redecideEntry
    )
where

import Domain.Book (BookCommand (..), BookError, decideReceived)
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Book.Step.Management
import Domain.Event
import Domain.Ledger.Journal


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
        FromRecurrence occurrence -> Just (redecideRecurrence knew entry occurrence)
        ScheduledReversalOf original -> Just (redecideScheduledReversal knew entry original)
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
