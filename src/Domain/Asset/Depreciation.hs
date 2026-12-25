{-# LANGUAGE OverloadedRecordDot #-}

-- | 定額法の償却の予定。最終期で端数を調整する。
module Domain.Asset.Depreciation
    ( ScheduledCharge (..)
    , calculateStraightLine
    , validateEstimate
    , plannedCharges
    , schedule
    )
where

import Data.Data (Data)
import Data.Ratio ((%))
import Data.Time.Calendar (Day, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Shared.Money
import Domain.Shared.Month (monthStart)
import Domain.Shared.Validation

import Domain.Decision qualified as Decision


data ScheduledCharge = ScheduledCharge {
    chargeMonth :: Day
    , chargeAmount :: Money
    , carryingAfter :: Money
    -- ^ この月までを予定どおりに償却したときの帳簿価額。見積りを改めた月からは、改めたときの帳簿価額から続く
    , chargeCalculation :: Decision.Calculation
    }
    deriving stock (Data, Eq, Generic, Show)


calculateStraightLine
    :: RoundingMethod -> Day -> Money -> Money -> Int -> Either [AssetError] [ScheduledCharge]
calculateStraightLine rounding start base residual life =
    plannedCharges rounding start base residual life
        <$ toEither (validateEstimate base (EstimateInput life residual))


validateEstimate :: Money -> EstimateInput -> Validation [AssetError] ()
validateEstimate base (EstimateInput life residual) =
    check (life > 0) InvalidUsefulLife
        *> check (minor base >= 0) NegativeAssetBase
        *> check
            (currency residual == currency base && minor residual >= 0 && minor residual <= minor base)
            InvalidResidual


plannedCharges :: RoundingMethod -> Day -> Money -> Money -> Int -> [ScheduledCharge]
plannedCharges rounding start base residual life = go (monthStart start) (minor base - minor residual) life
    where
        go date remaining months
            | months <= 0 = []
            | otherwise =
                let
                    (roundedValue, trace) = calculateRounding rounding (remaining % fromIntegral months)
                    value = base {minor = roundedValue}
                    calculation =
                        Decision.Calculation
                            "Straight-line monthly depreciation"
                            [ ("carrying base", fromInteger (minor base))
                            , ("residual value", fromInteger (minor residual))
                            , ("remaining depreciable amount", fromInteger remaining)
                            , ("remaining months", fromIntegral months)
                            ]
                            ["Divide the remaining depreciable amount by the remaining months and round once."]
                            value
                            (Just trace)
                in
                    ScheduledCharge date value (base {minor = minor residual + remaining - roundedValue}) calculation
                        : go (addGregorianMonthsClip 1 date) (remaining - roundedValue) (months - 1)


schedule :: EconomicResource -> AssetValuation -> [ScheduledCharge]
schedule resource value =
    case (resourceInput resource).availableOn of
        Nothing -> []
        Just date -> takeWhile inService (versions date (reverse (valuationEstimates value)))
    where
        inService charge = case value.disposal of
            Just (Disposal date _ _ _ _ _) -> chargeMonth charge <= monthStart date
            Nothing -> True
        versions _ [] = []
        versions available (version : rest) = case rest of
            [] -> charges
            next : _ ->
                takeWhile ((< monthStart next.effectiveFrom) . chargeMonth) charges <> versions available rest
            where
                EstimateInput life residual = version.estimateTerms
                charges =
                    plannedCharges
                        version.roundingMethod
                        (max available version.effectiveFrom)
                        version.carryingBase
                        residual
                        life
