{- | 値を書き換えた記録の控え（eyrie の設計書 3.7）。

並行する二つの書き換えは、どちらの順で当てても断る。後から当てた方を残すと、勝者を並び順で決めることになる。
まったく同じ書き換え（理由も同じ）は一つにまとめ、書いた者をすべて控える。
-}
module Domain.Book.Step.Writers
    ( Standpoint (..)
    , isKnown
    , Cell (..)
    , SettingKind (..)
    , Writers
    , noWriters
    , Claim (..)
    , claim
    , hasWritten
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountEvent (..), AccountId, SubaccountId)
import Domain.Book.Settings (BookEvent (..), BookSetting (..))
import Domain.Clearing (ClearingContent, ClearingEvent (..), ClearingId, clearingContent, replaces)
import Domain.Closing (CloseId, ClosingEvent (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (EntryId, JournalEvent (..), entryId)
import Domain.Management (ManagementEvent (..))


-- | 記録を書いた者の立場。@c@ は記録の名前。
data Standpoint c = Standpoint {
    self :: c
    , knows :: c -> Bool
    -- ^ その記録を、書いたときに知っていたか（祖先に持つか）
    }


-- | 自分の記録か、知っていた記録か。
isKnown :: Eq c => Standpoint c -> c -> Bool
isKnown at c = c == self at || knows at c


data SettingKind = NameSetting | EntitySetting | CurrencySetting | TimeZoneSetting
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 並行して書き換えられない範囲。
data Cell
    = SettingCell SettingKind
    | -- | 科目の名称・親・使用の状態・指定の要否。別々の項目でも、同じ科目への二つの変更は人が選ぶ
      AccountCell AccountId
    | SubaccountCell AccountId SubaccountId
    | -- | 仕訳の内容。下書きの作成・編集・破棄
      EntryCell EntryId
    | -- | 仕訳の確定。内容とは分ける。同じ下書きを二台が作った後に、片方だけが確定することがある
      PostingCell EntryId
    | -- | 重なって見える二つの仕訳を、別の取引だと確かめたこと
      DistinctionCell EntryId EntryId
    | -- | 期首の取崩しの予定の取りやめ
      ReversalPlanCell EntryId
    | -- | 消込の取消・訂正
      ClearingCell ClearingId
    | -- | 締めの再開
      CloseCell CloseId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 書き換えた値。消込の訂正は、取消と新しい内容を合わせて一つの値とする。
data Value = Value DomainEvent (Maybe ClearingContent)
    deriving stock (Eq, Show)


-- | 範囲ごとの、最後の書き換えと、それを書いた者。
newtype Writers c = Writers (Map Cell (Written c))
    deriving stock (Eq, Show)


data Written c = Written {
    writtenAs :: Value
    , writers :: Set c
    -- ^ 互いに知らない書き手だけ。知っている書き手を残すと、当てた順で控えが変わる
    }
    deriving stock (Eq, Show)


noWriters :: Writers c
noWriters = Writers Map.empty


data Claim c
    = -- | 何も書き換えないか、今の値を知った上での書き換え
      Writes (Writers c)
    | -- | 知らずに書いた、まったく同じ書き換え。状態は変えない
      Repeats (Writers c)
    | -- | 知らずに書いた、違う書き換え
      Clashes Cell


-- | 一つのイベントの書き換え。@following@ は、同じ記録の中でそれに続くイベント。
claim :: Ord c => Standpoint c -> [DomainEvent] -> DomainEvent -> Writers c -> Claim c
claim at following event kept@(Writers cells) = case overwritten following event of
    Nothing -> Writes kept
    Just (cell, value) -> case Map.lookup cell cells of
        Just written
            | not (all (isKnown at) (writers written)) ->
                if writtenAs written == value
                    then
                        Repeats
                            (put cell written {writers = Set.insert (self at) (Set.filter (not . isKnown at) (writers written))})
                    else Clashes cell
        _ -> Writes (put cell (Written value (Set.singleton (self at))))
    where
        put cell written = Writers (Map.insert cell written cells)


-- | その範囲の今の値を、自分が書いたか。
hasWritten :: Ord c => Standpoint c -> Cell -> Writers c -> Bool
hasWritten at cell (Writers cells) = maybe False (Set.member (self at) . writers) (Map.lookup cell cells)


-- | 前の値を消す書き換えなら、その範囲と値。加えるだけの記録にはない。
overwritten :: [DomainEvent] -> DomainEvent -> Maybe (Cell, Value)
overwritten following event = case event of
    ClearingEvent (ClearingCancelled i _) -> Just (ClearingCell i, Value event (replacementOf i))
    _ -> (,Value event Nothing) <$> cellOf event
    where
        replacementOf i =
            listToMaybe
                [clearingContent c | ClearingEvent (ClearingRecorded c) <- take 1 following, replaces c == Just i]


cellOf :: DomainEvent -> Maybe Cell
cellOf = \case
    BookEvent event -> case event of
        BookCreated _ -> Nothing
        BookSettingChanged _ new _ -> Just (SettingCell (kindOf new))
    AccountEvent event -> case event of
        AccountAdded _ -> Nothing
        SubaccountAdded _ _ -> Nothing
        AccountRenamed i _ _ _ -> Just (AccountCell i)
        AccountMoved i _ _ -> Just (AccountCell i)
        AccountDeactivated i _ -> Just (AccountCell i)
        AccountReactivated i _ -> Just (AccountCell i)
        SubaccountRequirementChanged i _ _ -> Just (AccountCell i)
        AxisRequirementSet i _ _ _ -> Just (AccountCell i)
        SubaccountChanged i s _ _ _ -> Just (SubaccountCell i s)
        SubaccountDeactivated i s _ -> Just (SubaccountCell i s)
        SubaccountReactivated i s _ -> Just (SubaccountCell i s)
    JournalEvent event -> case event of
        JournalDrafted e -> Just (EntryCell (entryId e))
        JournalDraftEdited e -> Just (EntryCell (entryId e))
        JournalDraftDiscarded i -> Just (EntryCell i)
        JournalPosted i _ -> Just (PostingCell i)
        EntriesDistinguished a (b :| []) _ -> Just (DistinctionCell (min a b) (max a b))
        EntriesDistinguished {} -> Nothing
    ManagementEvent (ReversalWithdrawn i _) -> Just (ReversalPlanCell i)
    ClosingEvent event -> case event of
        PeriodClosed _ -> Nothing
        FiscalYearClosed _ -> Nothing
        PeriodReopened i _ -> Just (CloseCell i)
        FiscalYearReopened i _ -> Just (CloseCell i)
    _ -> Nothing


kindOf :: BookSetting -> SettingKind
kindOf = \case
    RenameBook _ -> NameSetting
    ChangeEntity _ -> EntitySetting
    ChangeCurrency _ -> CurrencySetting
    ChangeTimeZone _ -> TimeZoneSetting
