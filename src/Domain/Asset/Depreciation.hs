{-# LANGUAGE OverloadedRecordDot #-}

-- | 定額法の償却の予定。最終期で端数を調整する。
module Domain.Asset.Depreciation
    ( ScheduledCharge (..)
    , calculateStraightLine
    , validateEstimate
    , ChargeBasis (..)
    , plannedCharges
    , scheduleWith
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Ratio ((%))
import Data.Time.Calendar (Day, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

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
    , chargeCalculation :: Maybe Decision.Calculation
    -- ^ 転記済みの月は 'Nothing'（計算過程は、転記したときの判断に残っている）
    }
    deriving stock (Data, Eq, Generic, Show)


calculateStraightLine
    :: RoundingMethod -> Day -> Money -> Money -> Int -> Either [AssetError] [ScheduledCharge]
calculateStraightLine rounding start base residual life =
    plannedCharges (ChargeBasis (const rounding) Map.empty) start base residual life
        <$ toEither (validateEstimate base (EstimateInput life residual))


validateEstimate :: Money -> EstimateInput -> Validation [AssetError] ()
validateEstimate base (EstimateInput life residual) =
    check (life > 0) InvalidUsefulLife
        *> check (minor base >= 0) NegativeAssetBase
        *> check
            (currency residual == currency base && minor residual >= 0 && minor residual <= minor base)
            InvalidResidual


{- | 見積り（耐用年数と残存価額）の外から与える、償却額の前提。月は月初の日で表す。
@roundingIn@ はその月の償却に適用される方針の端数処理、@postedIn@ は転記済みの償却額。
転記済みの額は、方針が後から変わっても計算し直さない。
-}
data ChargeBasis = ChargeBasis {
    roundingIn :: Day -> RoundingMethod
    , postedIn :: Map Day Integer
    }


{- | 各月に、残りの償却対象額を残りの月数で割って丸める。転記済みの月は転記した額をそのまま使うので、
途中で端数処理が変わっても、合計は償却対象額と一致する。
-}
plannedCharges :: ChargeBasis -> Day -> Money -> Money -> Int -> [ScheduledCharge]
plannedCharges basis start base residual life = go (monthStart start) (minor base - minor residual) life
    where
        go month remaining months
            | months <= 0 = []
            | otherwise =
                let
                    (amount, calculation) = case Map.lookup month basis.postedIn of
                        Just posted -> (posted, Nothing)
                        Nothing -> Just <$> calculated month remaining months
                    left = remaining - amount
                in
                    ScheduledCharge month (base {minor = amount}) (base {minor = minor residual + left}) calculation
                        : go (addGregorianMonthsClip 1 month) left (months - 1)
        calculated month remaining months =
            let
                (amount, trace) = calculateRounding (basis.roundingIn month) (remaining % fromIntegral months)
            in
                ( amount
                , Decision.Calculation
                    "Straight-line monthly depreciation"
                    [ ("carrying base", fromInteger (minor base))
                    , ("residual value", fromInteger (minor residual))
                    , ("remaining depreciable amount", fromInteger remaining)
                    , ("remaining months", fromIntegral months)
                    ]
                    ["Divide the remaining depreciable amount by the remaining months and round once."]
                    (base {minor = amount})
                    (Just trace)
                )


scheduleWith :: ChargeBasis -> EconomicResource -> AssetValuation -> [ScheduledCharge]
scheduleWith basis resource value =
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
                        basis
                        (max available version.effectiveFrom)
                        version.carryingBase
                        residual
                        life
