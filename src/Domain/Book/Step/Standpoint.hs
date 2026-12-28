-- | 記録を書いた者の立場（eyrie の設計書 3.6・8.11）。
module Domain.Book.Step.Standpoint
    ( Standpoint (..)
    , isKnown
    , Enrolled (..)
    , Backing (..)
    , uses
    , usesDevice
    , isRegistered
    )
where

import Data.Time.Clock (UTCTime)

import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId)
import Domain.Authority
import Domain.Authority.Speaker (Speaker)
import Domain.Membership (PeerId)


-- | 記録を書いた者の立場。@c@ は記録の名前。
data Standpoint c = Standpoint {
    self :: c
    , knows :: c -> Bool
    -- ^ その記録を、書いたときに知っていたか（祖先に持つか）
    , speaker :: Speaker
    -- ^ 誰として書いたか。書いた者の申告で、段は含まない
    , writtenAt :: UTCTime
    -- ^ 記録に書いてある時刻。書いた者の申告で、偽れる
    , backing :: Backing c
    }


-- | 記録の中の、登録の位置。登録した主体の名前になる。
data Enrolled c = Enrolled {
    enrolledIn :: c
    , enrolledAt :: Int
    }
    deriving stock (Eq, Ord, Show)


{- | 記録の後ろ盾になる権限。

使った権限は、eyrie が、書いた時点で有効で、本人がその権限を持ち、鍵を持つ主体なら署名もあることを確かめてから渡す。

@standing@ は書いた時点の主体の様子で、解決で外した分岐の登録と失効も効いている。@carried@ は、記録に付いている操作。
-}
data Backing c = Backing {
    standing :: Standing (Enrolled c)
    , used :: Uses (Enrolled c)
    , carried :: [Change (Enrolled c)]
    }


-- | 自分の記録か、知っていた記録か。
isKnown :: Eq c => Standpoint c -> c -> Bool
isKnown at c = c == self at || knows at c


uses :: Standpoint c -> Permission -> Bool
uses at permission = permission `Set.member` usedIn (used (backing at))


usesDevice :: Standpoint c -> PeerId -> Bool
usesDevice at = uses at . DeviceOf


-- | 書いた時点で、その利用者が登録されていて、外されていないか。
isRegistered :: Standpoint c -> ActorId -> Bool
isRegistered at p = any (Set.member (PersonOf p)) (active (standing (backing at)))
