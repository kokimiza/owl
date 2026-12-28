{- | 並行して二度使われた招待（eyrie の設計書 8.4・8.11）。

裏書きのない使用は、当てる前に除外されている。ここに二つ残るのは、どちらも裏書きされたときである。招待の秘密が漏れたおそれが
あるので、覚えのないパスキーを止めるまで知らせ続ける。本人のものだと確かめた記録だけでは消さない。もう一方がまだ使えるからである。
-}
module Domain.Book.Step.Joining (doubleJoinings) where

import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, InvitationId, NewCredential (..))
import Domain.Authority
import Domain.Book.Step.Directory


-- | 二つ以上の記録で使われ、足したパスキーの二つ以上がまだ使える招待と、その記録ごとの、まだ使えるパスキー。
doubleJoinings
    :: Ord c => Standing p -> Directory c -> Map InvitationId (Map c (ActorId, NewCredential))
doubleJoinings now = Map.filter isDoubled . Map.map (Map.filter isUsable) . joinings
    where
        permissions = foldMap id (active now)
        isUsable (a, new) = PersonOf a `Set.member` permissions && PasskeyOf a (newCredentialId new) `Set.member` permissions
        isDoubled usable = Set.size (Set.fromList [(newCredentialId new, keyOf new) | (_, new) <- Map.elems usable]) > 1
        keyOf = newCredentialKey
