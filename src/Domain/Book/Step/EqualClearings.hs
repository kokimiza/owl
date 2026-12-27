{- | まったく同じ消込の組（eyrie の設計書 8.4）。

二台で並行して記録した同じ消込は一回分、一台で続けて記録したものは二回分と数える。どの組に入るかを、届いた順ではなく
「同じ内容を、書いた人が何回知っていたか」で決めるので、どの順で届いても同じ組になる。
-}
module Domain.Book.Step.EqualClearings
    ( EqualClearings
    , noClearings
    , Place
    , placeOf
    , membersAt
    , join
    , isKnownThroughout
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Step.Writers (Standpoint (..), isKnown)
import Domain.Clearing (Clearing, ClearingContent, ClearingId, clearingContent, clearingId)


-- | 内容と、その内容の何回目か。
type Place = (ClearingContent, Int)


newtype EqualClearings c = EqualClearings (Map ClearingContent (Map Int (Set (ClearingId, c))))
    deriving stock (Eq, Show)


noClearings :: EqualClearings c
noClearings = EqualClearings Map.empty


-- | 書いた人が知っていた同じ内容の、次の回。
placeOf :: Eq c => Standpoint c -> Clearing -> EqualClearings c -> Place
placeOf at c (EqualClearings groups) = (content, 1 + maximum (0 : known))
    where
        content = clearingContent c
        known =
            [ turn
            | (turn, members) <- Map.toList (Map.findWithDefault Map.empty content groups)
            , any (isKnown at . snd) members
            ]


membersAt :: Place -> EqualClearings c -> Set (ClearingId, c)
membersAt (content, turn) (EqualClearings groups) =
    Map.findWithDefault Set.empty turn (Map.findWithDefault Map.empty content groups)


join :: Ord c => Standpoint c -> Clearing -> Place -> EqualClearings c -> EqualClearings c
join at c (content, turn) (EqualClearings groups) =
    EqualClearings
        ( Map.insertWith
            (Map.unionWith (<>))
            content
            (Map.singleton turn (Set.singleton (clearingId c, self at)))
            groups
        )


-- | その消込と同じ組の記録を、すべて知っているか。知らない記録があるまま取り消すと、知らない人の消込まで消える。
isKnownThroughout :: Eq c => Standpoint c -> Clearing -> EqualClearings c -> Bool
isKnownThroughout at c (EqualClearings groups) =
    and
        [ all (isKnown at . snd) members
        | members <- Map.elems (Map.findWithDefault Map.empty (clearingContent c) groups)
        , any ((== clearingId c) . fst) members
        ]
