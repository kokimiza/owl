{-# LANGUAGE OverloadedRecordDot #-}

-- | 資源の登録と、使い始めた日の記録の判断。
module Domain.Asset.Registration
    ( registerResource
    , makeAvailable
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation

import Domain.Fact qualified as Fact


registerResource
    :: AssetContext -> ResourceId -> ResourceInput -> AssetState -> Either [AssetError] [AssetEffect]
registerResource context i input state =
    assetChanged (ResourceRegistered (EconomicResource i input))
        <$ toEither
            ( check (not (isJust (findResource i state))) (DuplicateResourceId i)
                *> check (not (T.null (T.strip (resourceName input)))) MissingResourceName
                *> validateAvailable input (availableOn input)
                *> traverse_
                    ( \fact ->
                        check
                            (factKindMatches context fact [Fact.ResourceAcquisition, Fact.Purchase])
                            (InvalidAcquisitionFact fact)
                    )
                    (acquisitionFacts input)
            )


-- | 使い始めた日を記録する。一度記録した日は変えない。
makeAvailable :: ResourceId -> Day -> Reason -> AssetState -> Either [AssetError] [AssetEffect]
makeAvailable i date reason state = do
    resource <- requireResource i state
    let
        input = resourceInput resource
    assetChanged (ResourceMadeAvailable i date reason)
        <$ toEither
            (check (availableOn input == Nothing) (AlreadyAvailable i) *> validateAvailable input (Just date))


validateAvailable :: ResourceInput -> Maybe Day -> Validation [AssetError] ()
validateAvailable input = maybe (ok ()) (\date -> check (date >= acquiredOn input) AvailableBeforeAcquisition)
