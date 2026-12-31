-- | 証憑の原本がどの保存先にあるか（NFR-BKP-002）。バックアップに入らない原本を、どこで保全すべきかを示す。
module Query.OriginalPlacesView
    ( OriginalPlacesView (..)
    , originalPlaces
    , singleLocationCount
    )
where

import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, bookEvidence, bookStorage)
import Domain.Book.Context (findUsableLocations, isOriginalRedacted)
import Domain.Evidence (findAllEvidenceIds)
import Domain.Storage
    ( StorageId
    , StorageProvider
    , findAllStorage
    , locationInput
    , locationStorage
    , storageId
    )


-- | 抹消したものを除く原本の数（同じ原本が二つの保存先にあっても 1 と数える）と、その置き場所。
data OriginalPlacesView = OriginalPlacesView {
    originalCount :: Int
    , originalsAt :: [(StorageProvider, Int)]
    -- ^ 原本を置いてある保存先と、そこにある原本の数。同じ原本が二つの保存先にあれば、両方で数える
    , originalsWithoutPlace :: Int
    -- ^ どの保存先にあるか記録のない原本の数
    }
    deriving stock (Eq, Show)


-- | 帳簿全体で有効な所在の記録が一つだけの原本。到達可否や法定保存の判定とは独立。
singleLocationCount :: BookState -> Int
singleLocationCount state =
    length [() | e <- findAllEvidenceIds (bookEvidence state), [_] <- [findUsableLocations e state]]


originalPlaces :: BookState -> OriginalPlacesView
originalPlaces state =
    OriginalPlacesView {
        originalCount = length places
        , originalsAt =
            [ (provider, held)
            | provider <- findAllStorage (bookStorage state)
            , Just held <- [Map.lookup (storageId provider) perStorage]
            ]
        , originalsWithoutPlace = length (filter Set.null places)
        }
    where
        places =
            [ Set.fromList (map (locationStorage . locationInput) (findUsableLocations e state))
            | e <- findAllEvidenceIds (bookEvidence state)
            , not (isOriginalRedacted e state)
            ]
        perStorage :: Map StorageId Int
        perStorage = Map.fromListWith (+) [(s, 1) | held <- places, s <- Set.toList held]
