{- | 何を読むか（実行せずに取り出せる）と、読んだものから結果を作る関数の組（設計書 6.13.1・6.33.4）。

読むものを別に宣言すると、宣言と実際に読むものが食い違う。ここでは、頼んだ入力しか受け取れないので食い違わない。
読んだ値で次に読むものを変えられると、実行の前に取り出せなくなるので、Monad にはしない。
-}
module Domain.Shared.Reads
    ( Reads
    , reading
    , inputsOf
    , runReads
    )
where

import Data.Functor.Const (Const (..))


-- | 入力の種類 @i@（@i v@ は、値の型が @v@ の入力）から読んで @a@ を作る。
newtype Reads i a = Reads (forall f. Applicative f => (forall v. i v -> f v) -> f a)


instance Functor (Reads i) where
    fmap f (Reads run) = Reads \supply -> fmap f (run supply)


instance Applicative (Reads i) where
    pure a = Reads \_ -> pure a
    Reads f <*> Reads a = Reads \supply -> f supply <*> a supply


-- | 入力を一つ読む。
reading :: i v -> Reads i v
reading input = Reads \supply -> supply input


-- | 読む入力のすべて。値は要らない。
inputsOf :: Monoid m => (forall v. i v -> m) -> Reads i a -> m
inputsOf name (Reads run) = getConst (run (Const . name))


-- | 入力を与えて結果を作る。与えられない入力があるときは、失敗を集める Applicative（'Domain.Shared.Validation'）で与える。
runReads :: Applicative f => (forall v. i v -> f v) -> Reads i a -> f a
runReads supply (Reads run) = run supply
