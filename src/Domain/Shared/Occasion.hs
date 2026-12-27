-- | 判断する場面。
module Domain.Shared.Occasion
    ( Occasion (..)
    )
where


{- | 記録するときか、受け取った記録を確かめるときか。

並行した記録は、書いた人が知らないうちに科目の設定やマスタが変わっていることがある。1 台でも記録の後なら変えられる
設定は、受け取った記録を断る理由にしない。断ると、当てる順によって競合になる。
-}
data Occasion = Recording | Receiving
    deriving stock (Eq, Show)
