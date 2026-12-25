-- | 状態の部分を読む入口
module Query.TracePart.Source
    ( Source (..)
    , Group (..)
    , groupOf
    , buildGroup
    , whole
    , scoped
    )
where

import Data.Functor.Identity (Identity (..))
import Data.Maybe (mapMaybe)
import Data.Set (Set)

import Data.Set qualified as Set

import Domain.Book (BookState)
import Domain.Shared.Reads (Reads, inputsOf, reading, runReads)
import Query.TracePart.Scope


{- | 状態の部分と、その取り出し方。Tx が変えた範囲（'ItemScope'）は、読み取りの引数にせず、ここで受け取る。
グループが範囲によらない値になるので、読む部分の一覧は一度だけ求めればよい（Tx ごとに求め直さない）。
-}
data Source v = Source Part (ItemScope -> BookState -> v)


-- | 関係・ノードのグループと、それが読む部分。
data Group a = Group {
    groupParts :: Set Part
    , groupReads :: Reads Source [a]
    }


-- | 読む部分は、読み取りそのものから取り出す。
groupOf :: Reads Source [a] -> Group a
groupOf reads' = Group (inputsOf (\(Source part _) -> Set.singleton part) reads') reads'


-- | 範囲の中の記録だけを渡して、グループを作る。
buildGroup :: ItemScope -> BookState -> Group a -> [a]
buildGroup scope state = runIdentity . runReads (\(Source _ select) -> Identity (select scope state)) . groupReads


-- 範囲の中の記録 --------------------------------------------------------------

-- | 部分の全体を読む。
whole :: Part -> (BookState -> v) -> Reads Source v
whole part select = reading (Source part (const select))


-- | 範囲の中のものを読む。すべてなら @every@、識別子の集合なら @find@ で引けたものだけ。
scoped
    :: Part
    -> (BookState -> s)
    -> (ItemScope -> Maybe (Set k))
    -> (k -> s -> Maybe a)
    -> (s -> [a])
    -> Reads Source [a]
scoped part select keysOf find every = reading (Source part records)
    where
        records scope state = case keysOf scope of
            Nothing -> every (select state)
            Just keys -> mapMaybe (`find` select state) (Set.toList keys)
