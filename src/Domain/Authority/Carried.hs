{- | 記録に付いている権限の操作と、イベントから求めた操作との照合（eyrie の設計書 8.11）。

eyrie は、登録の操作に付いた公開鍵で、その主体の署名を確かめる。本文に書いた鍵は見ない。二つが違う記録を受け入れると、
画面に示す鍵とは別の鍵を持つ者が書けるようになる。鍵を比べるのは、ここだけとする。
-}
module Domain.Authority.Carried
    ( Basis (..)
    , Carried (..)
    , Demand (..)
    , satisfies
    , audience
    , exposed
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Authority
import Domain.Authority.Key


{- | 書いた時点の様子。自分の記録に付いている操作は、まだ入っていない。解決で外した分岐の登録と失効は、効いている。

@standing@ には、登録した記録が採用された主体だけを入れる。断られた記録で登録された主体は、失効させるまで @lingering@ に残る。
数えてよいのは、止める相手としてだけである。鍵の渡し先や、残っている Owner や、許しに数えてはならない。
-}
data Basis p = Basis {
    standing :: Standing p
    , lingering :: Map p (Set Permission)
    , used :: Uses p
    , writer :: Maybe p
    -- ^ 著者。最初の記録では、まだ登録がないので、ない
    , verifiers :: Map p VerifyingKey
    -- ^ これまでに登録した主体の公開鍵。登録の操作に付いていたもの
    , holders :: Map RecordKeyName (Set p)
    -- ^ 記録の鍵ごとの、渡した者と渡された者
    , issuers :: Map p p
    -- ^ 登録ごとの、それを書いた著者。失効した端末が出した招待を、一緒に止めるのに使う
    }


-- | 記録に付いている操作と、登録する主体の公開鍵。
data Carried p = Carried {
    change :: Change p
    , verifiedBy :: Maybe VerifyingKey
    }
    deriving stock (Eq, Generic, Show)


-- | イベントから求めた、付いていなければならない操作。
data Demand p
    = Exactly (Carried p)
    | -- | 次の復旧の鍵。どの鍵かはイベントに書かれないので、使ったことのない鍵であることだけを求める
      NewSuccessor
    | -- | 渡したことのない記録の鍵を、ちょうどこの相手に渡す
      NewKeyTo (Set (Recipient p))
    deriving stock (Eq, Show)


satisfies :: Ord p => Basis p -> Carried p -> Demand p -> Bool
satisfies basis carried = \case
    Exactly wanted -> carried == wanted
    NewSuccessor -> case carried of
        Carried (EnrollingSuccessor permissions) (Just key@(RecoveryVerifier _)) ->
            permissions == permissionsOf RecoveryKey && key `notElem` verifiers basis
        _ -> False
    NewKeyTo recipients -> case carried of
        Carried (HandingKey name to) Nothing -> to == recipients && Map.notMember name (holders basis)
        _ -> False


{- | 断られた記録で登録された主体に、渡ってしまった記録の鍵。

封筒が届いた時点で読めるので、採否でも失効でも取り戻せない。その鍵で書いたものは、過去の分も含めて読まれたとみなす。
防げるのは、新しい鍵に替えた後の記録だけである。
-}
exposed :: Ord p => Basis p -> Map p (Set RecordKeyName)
exposed basis =
    Map.fromListWith
        Set.union
        [ (p, Set.singleton name)
        | (name, among) <- Map.toList (holders basis)
        , p <- Set.toList (Set.intersection among (Map.keysSet (lingering basis)))
        ]


{- | 記録の鍵を渡す相手：その記録の変更をすべて当てた後に有効な、端末と復旧の鍵の、主体のすべて。

同じ名前の端末の有効な登録が二つあれば、二つとも数える。一方だけに渡すと、もう一方で書いている端末が読めなくなる。
この記録で使った復旧の鍵は、もう使えないので除き、代わりに後継を数える。
-}
audience :: Ord p => Basis p -> [Change p] -> Set (Recipient p)
audience basis changes =
    Set.fromList $
        [ Already p
        | (p, permissions) <- Map.toList (active (standing basis))
        , readsRecords permissions
        , Set.notMember p stopped
        , not (any (Set.member Recovery) (Map.lookup p (used basis)))
        ]
            <> [EnrolledAlong at | (at, one) <- zip [0 ..] changes, any readsRecords (enrolls one)]
    where
        stopped = Set.fromList [p | Revoking p <- changes]
        enrolls = \case
            Enrolling permissions _ _ -> Just permissions
            EnrollingSuccessor permissions -> Just permissions
            _ -> Nothing
