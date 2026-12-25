-- | 資金繰り予測のタブ（設計書 6.24.7）。
module Interface.Presenter.Management.Budget.Forecast
    ( forecastScreen
    )
where

import Data.Foldable (toList)
import Data.List (unsnoc)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Presenter.Management.Budget.ForecastNote
import Interface.Presenter.Management.Budget.Format
import Interface.Presenter.Management.Budget.Screen
import Query.ManagementView


forecastScreen :: Language -> ManagementScreen -> ForecastReport -> ManagementScreen
forecastScreen lang screen report =
    let
        baselineOf date = lookup date (frBaseline report)
        page =
            filled
                screen
                [ managementText lang $
                    ForecastContext
                        (T.show (frOrigin report))
                        (frHorizonWeeks report)
                        (groupDigits (frOpeningCash report))
                , managementText lang ForecastIntervalDefinition
                ]
                ( map
                    (managementText lang)
                    [ ForecastColumnDate
                    , ForecastColumnMedian
                    , ForecastColumnLower
                    , ForecastColumnUpper
                    , ForecastColumnBaseline
                    ]
                )
                [ [ T.show (fbrDate band)
                  , groupDigits (fbrMedian band)
                  , groupDigits (fbrLower band)
                  , groupDigits (fbrUpper band)
                  , maybe (managementText lang CommonNoValue) groupDigits (baselineOf (fbrDate band))
                  ]
                | band <- frBands report
                ]
                [ [ managementText lang $
                        ForecastDetailRow
                            (T.show (fbrDate band))
                            (groupDigits (fbrMedian band))
                            (groupDigits (fbrLower band))
                            (groupDigits (fbrUpper band))
                            (maybe (managementText lang CommonNoValue) groupDigits (baselineOf (fbrDate band)))
                  ]
                | band <- frBands report
                ]
                ( if null (frBands report) && null (frBaseline report)
                    then Just (managementText lang ForecastEmpty)
                    else Nothing
                )
        scaleLow =
            minimum
                ( 0
                    : [fromInteger (fbrLower band) | band <- frBands report]
                        <> [fromInteger amount | (_, amount) <- frActualCash report]
                        <> [fromInteger amount | (_, amount) <- frBaseline report]
                )
        scaleHigh =
            maximum
                ( 0
                    : [fromInteger (fbrUpper band) | band <- frBands report]
                        <> [fromInteger amount | (_, amount) <- frActualCash report]
                        <> [fromInteger amount | (_, amount) <- frBaseline report]
                )
        latestActual = fromInteger . snd . snd <$> unsnoc (frActualCash report)
    in
        page {
            msBands =
                [ ( managementText lang (ForecastBandLabel (T.show (fbrDate band)))
                  , scaleLow
                  , scaleHigh
                  ,
                      ( fromInteger (fbrLower band)
                      , fromInteger (fbrMedian band)
                      , fromInteger (fbrUpper band)
                      )
                  , latestActual
                  )
                | band <- frBands report
                ]
                    <> [ ( managementText lang (ForecastBstsBandLabel (periodText lang period))
                         , bstsScaleLow report
                         , bstsScaleHigh report
                         , (lower, median, upper)
                         , lookup period (frBstsActual report)
                         )
                       | (period, lower, median, upper) <- frBstsBands report
                       ]
            , msSpark = forecastSpark lang report
            , msNotes = forecastNotes lang report scaleLow scaleHigh
            }


forecastSpark :: Language -> ForecastReport -> Maybe (Text, [Double], Text)
forecastSpark lang report =
    let
        points =
            frActualCash report
                <> [ (fbrDate band, fbrMedian band)
                   | band <- frBands report
                   ]
    in
        case nonEmpty points of
            Nothing -> Nothing
            Just spark ->
                let
                    amounts = fmap snd spark
                in
                    Just
                        ( managementText lang ForecastSparkLabel
                        , map fromInteger (toList amounts)
                        , managementText lang $
                            ForecastSparkAxis
                                (T.show (fst (NE.head spark)))
                                (T.show (fst (NE.last spark)))
                                (groupDigits (minimum amounts))
                                (groupDigits (maximum amounts))
                        )


bstsScaleLow :: ForecastReport -> Double
bstsScaleLow report =
    minimum
        ( 0
            : [lower | (_, lower, _, _) <- frBstsBands report]
                <> [amount | (_, amount) <- frBstsActual report]
        )


bstsScaleHigh :: ForecastReport -> Double
bstsScaleHigh report =
    maximum
        ( 0
            : [upper | (_, _, _, upper) <- frBstsBands report]
                <> [amount | (_, amount) <- frBstsActual report]
        )
