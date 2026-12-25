{- | 読み取りモデル：定期取引の発生回（設計書 6.24.3、FR-MGT-003、MG9・MG10）。

発生回が処理済みかは、発生回から作った仕訳の今の姿から決める。取り消した仕訳は数えず、訂正した仕訳は訂正後のものを示す。
定期取引の登録は証憑の代わりにならないので、仕訳ごとの証憑の状態を添える。
-}
module Query.RecurringView
    ( OccurrenceStatus (..)
    , RecurringOccurrenceView (..)
    , recurringView
    , attentionOccurrences
    , isPending
    , RecurringRecords (..)
    , recurringRecords
    )
where

import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day, addGregorianYearsClip)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (Debit))
import Domain.Book.Transaction (TxHeader (..))
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceState, SubjectEvidenceStatus, deriveSubjectEvidenceStatus)
import Domain.Ledger.JournalEntry
import Domain.Management
import Domain.Management.Tags (Occurrence (..), RecurringId)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (RefJournal))


data OccurrenceStatus
    = -- | 発生日が来たが、仕訳も下書きもない
      Unprocessed
    | DraftedOccurrence EntryId
    | PostedOccurrence EntryId
    | Upcoming
    deriving stock (Eq, Show)


data RecurringOccurrenceView = RecurringOccurrenceView {
    rovRecurring :: RecurringTransaction
    , rovOccurrence :: Occurrence
    , rovStatus :: OccurrenceStatus
    , rovEvidence :: Maybe SubjectEvidenceStatus
    -- ^ 仕訳か下書きがある回の、証憑の状態
    , rovAmount :: Maybe Integer
    -- ^ 仕訳か下書きがあればその額、なければ予定の額。決まっていなければ 'Nothing'
    }
    deriving stock (Eq, Show)


-- | 開始から、基準の日の 1 年後（それより前に終わるなら終わり）までの発生回を、発生日の順に返す。
recurringView
    :: Day -> ManagementContext -> ManagementState -> EvidenceState -> [RecurringOccurrenceView]
recurringView today context state evidence =
    sortOn
        (occurrenceDay . rovOccurrence)
        [ viewOf rec occ (Map.lookup occ entries)
        | rec <- findAllRecurring state
        , Just range <- [mkDateRange (riStartsOn (recurringContent rec)) (addGregorianYearsClip 1 today)]
        , occ <- occurrences rec range
        ]
    where
        entries = occurrenceEntries (managementLedger context)
        viewOf rec occ entry =
            RecurringOccurrenceView {
                rovRecurring = rec
                , rovOccurrence = occ
                , rovStatus = maybe (waiting occ) statusOf entry
                , rovEvidence = (\e -> deriveSubjectEvidenceStatus (RefJournal (entryId e)) evidence) <$> entry
                , rovAmount = maybe (planned rec (occurrenceDay occ)) (Just . debitTotal) entry
                }
        planned rec day =
            either
                (const Nothing)
                (\ls -> Just (sum [minor (toMoney (liAmount l)) | l <- ls, liSide l == Debit]))
                (occurrenceLines (managementTemplates context) rec day)
        waiting occ = if occurrenceDay occ <= today then Unprocessed else Upcoming
        statusOf e = case entryStatus e of
            Draft -> DraftedOccurrence (entryId e)
            Posted -> PostedOccurrence (entryId e)


-- | 登録・金額の変更・停止を記録した Tx と理由。
data RecurringRecords = RecurringRecords {
    registeredIn :: Maybe (Id 'KTx)
    , repricedIn :: [(Day, Reason, Id 'KTx)]
    -- ^ 適用開始日・理由・記録した Tx（記録した順。同じ日の後の記録が、前のものを置き換える）
    , stoppedIn :: Maybe (Id 'KTx)
    }
    deriving stock (Eq, Show)


recurringRecords :: [(TxHeader, [DomainEvent])] -> RecurringId -> RecurringRecords
recurringRecords history i =
    RecurringRecords {
        registeredIn = listToMaybe [tx | (tx, RecurringRegistered j _) <- recorded, j == i]
        , repricedIn = [(from, reason, tx) | (tx, RecurringAmountChanged j from _ reason) <- recorded, j == i]
        , stoppedIn = listToMaybe [tx | (tx, RecurringStopped j _ _) <- recorded, j == i]
        }
    where
        recorded = [(txId header, event) | (header, events) <- history, ManagementEvent event <- events]


-- | 画面に並べる回：処理していない回と下書きの回すべてと、定期取引ごとの次の回（発生日の順）。
attentionOccurrences :: [RecurringOccurrenceView] -> [RecurringOccurrenceView]
attentionOccurrences views =
    [ v
    | v <- views
    , isPending v || (rovStatus v == Upcoming && Map.lookup (idOf v) nextDays == Just (dayOf v))
    ]
    where
        idOf = recurringId . rovRecurring
        dayOf = occurrenceDay . rovOccurrence
        nextDays = Map.fromListWith min [(idOf v, dayOf v) | v <- views, rovStatus v == Upcoming]


-- | まだ確定していない、発生日の来た回か。
isPending :: RecurringOccurrenceView -> Bool
isPending v = case rovStatus v of
    Unprocessed -> True
    DraftedOccurrence _ -> True
    PostedOccurrence _ -> False
    Upcoming -> False
