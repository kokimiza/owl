{- | 試験用の小さな応用：預り金の口座、請求の消し込み、月の締め。

支配イベントのほかに、残高の範囲（出して入れれば戻る条件）、消し込みの残り（戻らない条件）、締め（件数と照らす条件）、
名前（書き換える値）を一つずつ持ち、分岐を合わせるときの難しさがそろうようにしてある。
-}
module Eyrie.Testing.Bank
    ( Permission (..)
    , Event (..)
    , Balances (..)
    , Problem (..)
    , bank
    , bankRule
    )
where

import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie


data Permission
    = -- | 記録する
      Write
    | -- | 主体を登録・失効・縮小する
      Manage
    | -- | 承認する（利用者）
      Approve
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Event
    = -- | 月・口座・金額
      Deposit Int Int Int
    | Withdrawal Int Int Int
    | -- | 番号・金額
      Bill Int Int
    | Settle Int Int
    | -- | 月と、締める側が見た件数
      Close Int Int
    | -- | 口座・新しい名前
      Rename Int Int
    | -- | 支配イベント。状態は変えない
      Administer
    deriving stock (Eq, Ord, Show)


data Balances = Balances {
    balances :: Map Int Int
    , outstanding :: Map Int Int
    , entered :: Map Int Int
    -- ^ 月ごとの件数
    , closed :: Set Int
    , names :: Map Int (Int, CommitId)
    -- ^ 名前と、それを付けたコミット
    }
    deriving stock (Eq, Show)


data Problem
    = NotPositive
    | MonthClosed Int
    | Overdrawn Int
    | DuplicateBill Int
    | UnknownBill Int
    | OverSettled Int
    | CountDiffers Int
    | -- | 知らないうちに書き換えられていた。相手のコミット
      RenamedBy CommitId
    | -- | 知らないコミットの値を、抹消しようとした
      UnknownValue CommitId
    deriving stock (Eq, Show)


-- | @Manage@ を持つ著者だけが、自分の持つ権限の範囲で登録できる。登録の裏書きになるのは、著者が @Manage@ を使ったコミットだけ。
bank :: Rules Permission [Event] Balances Problem
bank = Rules {powers = Powers permitted resolves word enrols, chosen = Map.empty, rule = bankRule}
    where
        resolves authority signed = holds (author signed) Write authority
        word authority signed
            | any (Set.member Manage) (Map.lookup (author signed) (relies signed)) = ForEnrolments
            | holds (author signed) Write authority = ForRecords
            | otherwise = NoWord
        enrols = \case
            Enrol _ -> True
            EnrolForOneUse _ -> True
            _ -> False
        permitted authority signed control =
            holds (author signed) Manage authority && case control of
                Enrol enrolment -> all (\p -> p == Approve || holds (author signed) p authority) (grants enrolment)
                Revoke _ -> True
                Withdraw _ _ -> True
                EnrolForOneUse _ -> True
                Entrust _ _ -> True


bankRule :: Rule Permission [Event] Balances Problem
bankRule =
    Rule
        (Balances Map.empty Map.empty Map.empty Set.empty Map.empty)
        (\at events s -> foldM (apply at) s events)
    where
        apply at s = \case
            Administer -> Right s
            Deposit month account amount -> money month account amount amount s
            Withdrawal month account amount -> money month account amount (negate amount) s
            Rename account name -> case Map.lookup account (names s) of
                Just (_, by) | by /= self at && not (knows at by) -> Left (RenamedBy by)
                _ -> Right s {names = Map.insert account (name, self at) (names s)}
            Bill number amount
                | amount <= 0 -> Left NotPositive
                | Map.member number (outstanding s) -> Left (DuplicateBill number)
                | otherwise -> Right s {outstanding = Map.insert number amount (outstanding s)}
            Settle number amount
                | amount <= 0 -> Left NotPositive
                | otherwise -> case Map.lookup number (outstanding s) of
                    Nothing -> Left (UnknownBill number)
                    Just remaining
                        | amount > remaining -> Left (OverSettled number)
                        | otherwise -> Right s {outstanding = Map.insert number (remaining - amount) (outstanding s)}
            Close month count
                | Set.member month (closed s) -> Left (MonthClosed month)
                | Map.findWithDefault 0 month (entered s) /= count -> Left (CountDiffers month)
                | otherwise -> Right s {closed = Set.insert month (closed s)}
        money month account amount change s
            | amount <= 0 = Left NotPositive
            | Set.member month (closed s) = Left (MonthClosed month)
            | after < 0 = Left (Overdrawn account)
            | otherwise =
                Right
                    s {
                        balances = Map.insert account after (balances s)
                        , entered = Map.insertWith (+) month 1 (entered s)
                        }
            where
                after = Map.findWithDefault 0 account (balances s) + change
