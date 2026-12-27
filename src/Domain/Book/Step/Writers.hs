{- | 値を書き換えた記録の控え（eyrie の設計書 3.7）。

並行する二つの書き換えは、どちらの順で当てても断る。後から当てた方を残すと、勝者を並び順で決めることになる。
まったく同じ書き換え（理由も同じ）は一つにまとめ、書いた者をすべて控える。
-}
module Domain.Book.Step.Writers
    ( Standpoint (..)
    , Cell (..)
    , SettingKind (..)
    , Writers
    , noWriters
    , Claim (..)
    , claim
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountEvent (..), AccountId, SubaccountId)
import Domain.Book.Settings (BookEvent (..), BookSetting (..))
import Domain.Event (DomainEvent (..))


-- | 記録を書いた者の立場。@c@ は記録の名前。
data Standpoint c = Standpoint {
    self :: c
    , knows :: c -> Bool
    -- ^ その記録を、書いたときに知っていたか（祖先に持つか）
    }


data SettingKind = NameSetting | EntitySetting | CurrencySetting | TimeZoneSetting
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 並行して書き換えられない範囲。
data Cell
    = SettingCell SettingKind
    | -- | 科目の名称・親・使用の状態・指定の要否。別々の項目でも、同じ科目への二つの変更は人が選ぶ
      AccountCell AccountId
    | SubaccountCell AccountId SubaccountId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 範囲ごとの、最後の書き換えと、それを書いた者。
newtype Writers c = Writers (Map Cell (Written c))
    deriving stock (Eq, Show)


data Written c = Written {
    writtenAs :: DomainEvent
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


claim :: Ord c => Standpoint c -> DomainEvent -> Writers c -> Claim c
claim at event kept@(Writers cells) = case overwritten event of
    Nothing -> Writes kept
    Just cell -> case Map.lookup cell cells of
        Just written
            | not (all known (writers written)) ->
                if writtenAs written == event
                    then
                        Repeats
                            (put cell written {writers = Set.insert (self at) (Set.filter (not . known) (writers written))})
                    else Clashes cell
        _ -> Writes (put cell (Written event (Set.singleton (self at))))
    where
        known c = c == self at || knows at c
        put cell written = Writers (Map.insert cell written cells)


-- | 前の値を消す書き換えなら、その範囲。加えるだけの記録にはない。
overwritten :: DomainEvent -> Maybe Cell
overwritten = \case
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
    _ -> Nothing


kindOf :: BookSetting -> SettingKind
kindOf = \case
    RenameBook _ -> NameSetting
    ChangeEntity _ -> EntitySetting
    ChangeCurrency _ -> CurrencySetting
    ChangeTimeZone _ -> TimeZoneSetting
