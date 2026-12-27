-- | 定期取引の発生回から下書きを作る（設計書 6.24.3、MG8・MG9）。確定はしない。
module Domain.Management.RecurrenceService
    ( draftRecurrence
    , receiveRecurrence
    , occurrenceEntries
    , unprocessedOccurrences
    , isAfterStop
    , recurrencePostingKey
    )
where

import Data.Bifunctor (bimap)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Ledger.JournalEntry
import Domain.Management.Context
import Domain.Management.Error
import Domain.Management.Recurring
import Domain.Management.State
import Domain.Management.Tags
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Positive)


{- | 発生回の下書きを作る（MG9）。

既に下書き・確定の仕訳がある発生回は作らない。転記キーの一意性（J7）でも二重の確定を防ぐ。
取り消した仕訳は数えないので、取り消した後には作り直せる。
毎回額の違う取引のために、この回だけの金額を明細の番号ごとに渡せる（履歴は変えない）。
証憑の有無は 'Query.RecurringView' が示す。
-}
draftRecurrence
    :: ManagementContext
    -> EntryId
    -> Occurrence
    -> [(Int, Positive)]
    -> ManagementState
    -> Either [ManagementError] JournalEvent
draftRecurrence ctx newEntry occurrence given =
    draftOccurrence ctx newEntry occurrence \rec ->
        linesFor (managementTemplates ctx) rec (occurrenceDay occurrence) given


{- | 届いた、発生回の下書きを判断し直す。

金額は、この回だけの金額として渡せるので、並行した金額の変更で断らない。明細は型と同じであることを求める。
書いた人の知らないうちに仕訳辞書が変わっていれば、記録した明細の貸借だけを確かめる。
-}
receiveRecurrence
    :: ManagementContext
    -> JournalEntry
    -> Occurrence
    -> ManagementState
    -> Either [ManagementError] JournalEvent
receiveRecurrence ctx entry occurrence =
    draftOccurrence ctx (entryId entry) occurrence \rec ->
        if hasSeenLines ctx (recurringContent rec)
            then
                linesFor
                    (managementTemplates ctx)
                    rec
                    day
                    [(lineNo line, lineAmount line) | line <- journalLines entry]
            else validateOccurrenceBalance day (map lineInputOf (journalLines entry))
    where
        day = occurrenceDay occurrence


draftOccurrence
    :: ManagementContext
    -> EntryId
    -> Occurrence
    -> (RecurringTransaction -> Either [ManagementError] [LineInput])
    -> ManagementState
    -> Either [ManagementError] JournalEvent
draftOccurrence ctx newEntry occurrence linesOf state = do
    rec <-
        maybe (Left [RecurringNotFound (occurrenceRecurring occurrence)]) Right $
            findRecurring (occurrenceRecurring occurrence) state
    validateOccurrence (managementOccasion ctx) occurrence rec
    case Map.lookup occurrence (occurrenceEntries (managementLedger ctx)) of
        Just existing -> Left [OccurrenceAlreadyDrafted occurrence (entryId existing)]
        Nothing -> Right ()
    lines' <- linesOf rec
    bimap (pure . DraftRejected) JournalDrafted $
        createDraftEntry
            newEntry
            DraftInput {
                diKind = Regular
                , diDate = day
                , diDescription = riDescription (recurringContent rec)
                , diLines = lines'
                , diOrigin = FromRecurrence occurrence
                , diPostingKey = Just (recurrencePostingKey occurrence)
                , diReversal = Nothing
                }
    where
        day = occurrenceDay occurrence


-- | 発生回ごとの、会計上の効果を持つ仕訳か下書き（取り消したものは含まない）。
occurrenceEntries :: LedgerState -> Map Occurrence JournalEntry
occurrenceEntries = standingEntries \case
    FromRecurrence occ -> Just occ
    _ -> Nothing


-- | 発生日がその日までに来ていて、仕訳も下書きもない発生回（発生日の順）。止めた取引の、止める前の回も含む。
unprocessedOccurrences :: Day -> ManagementState -> LedgerState -> [Occurrence]
unprocessedOccurrences today state ledger =
    sortOn
        occurrenceDay
        [ occ
        | rec <- findAllRecurring state
        , Just range <- [mkDateRange (riStartsOn (recurringContent rec)) today]
        , occ <- occurrences rec range
        , occ `Map.notMember` entries
        ]
    where
        entries = occurrenceEntries ledger


{- | 定期取引を止めた日か、その後の回か（MG10）。

記帳した後に止めても、並行して止めても、確定した仕訳は変えない。日割りや解約月の分として正しいこともあるので、
取り消すかどうかは人が決める。
-}
isAfterStop :: ManagementState -> Occurrence -> Bool
isAfterStop state occurrence = case recurringStatus <$> findRecurring (occurrenceRecurring occurrence) state of
    Just (RecurringInactive from _) -> from <= occurrenceDay occurrence
    _ -> False


-- | 発生回の転記キー（J7：同じ発生回の確定は高々一つ）。
recurrencePostingKey :: Occurrence -> PostingKey
recurrencePostingKey occurrence =
    PostingKey ("recurrence/" <> UUID.toText recurring <> "/" <> T.show (occurrenceDay occurrence))
    where
        Id recurring = occurrenceRecurring occurrence
