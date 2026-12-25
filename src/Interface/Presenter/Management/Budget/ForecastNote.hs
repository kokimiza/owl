-- | 資金繰り予測の、集計・モデル・前提・警告の注記。
module Interface.Presenter.Management.Budget.ForecastNote
    ( forecastNotes
    , collectionNotes
    , plannedNotes
    , basisNotes
    , conditionLine
    , shortfallNotes
    , warningNotes
    , modelNotes
    , counterpartyNotes
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Presenter.Management.Budget.Format
import Query.ManagementView


forecastNotes :: Language -> ForecastReport -> Double -> Double -> [Text]
forecastNotes lang report scaleLow scaleHigh =
    collectionNotes lang report
        <> plannedNotes lang report
        <> basisNotes lang report
        <> shortfallNotes lang report
        <> [ managementText lang $
                ForecastScaleLine
                    (groupDigits (round scaleLow))
                    (groupDigits (round scaleHigh))
           | not (null (frBands report))
           ]
        <> [managementText lang ForecastModelTitle]
        <> concatMap (modelNotes lang) (frModels report)
        <> counterpartyNotes lang report
        <> [managementText lang ForecastBstsTitle | not (null (frBstsBands report))]
        <> warningNotes lang report
        <> detailNotes lang report
        <> [conditionLine lang report]


-- | 計算を再現するための条件（FR-MGT-014）。
conditionLine :: Language -> ForecastReport -> Text
conditionLine lang report =
    managementText lang $
        ForecastConditionLine
            (fromMaybe (managementText lang CommonNoValue) (frBase report))
            (groupDigits (toInteger (frRuns report)))
            (T.show (frSeed report))


collectionNotes :: Language -> ForecastReport -> [Text]
collectionNotes lang report =
    [ managementText lang $
        ForecastCollectionsLine
            (groupDigits (frExpectedCollections report))
            (frOpenItemCount report)
            (groupDigits (frReceivableTotal report))
            (groupDigits (frPayableTotal report))
    ]


-- | 決済時期の推定に使った記録と、みなした期日の根拠。
basisNotes :: Language -> ForecastReport -> [Text]
basisNotes lang report =
    estimates
        <> [ managementText lang (ForecastAssumedDue basis count (groupDigits total))
           | (basis, count, total) <- frAssumedDues report
           ]
    where
        estimates
            | null (frEstimates report) = []
            | otherwise =
                managementText lang ForecastEstimateTitle
                    : [ managementText lang $
                            ForecastEstimateLine
                                (esCounterparty row)
                                (esSegment row)
                                (esItems row)
                                (groupDigits (esTotal row))
                                (esScope row)
                                (esSettled row)
                      | row <- frEstimates report
                      ]
                        <> [managementText lang ForecastCovariatesUsed | any esUsesCovariates (frEstimates report)]


-- | 資金不足の確率。確率的な予測を出せなければ、そのことを言う。
shortfallNotes :: Language -> ForecastReport -> [Text]
shortfallNotes lang report =
    [managementText lang ForecastProbabilisticNo | not (frProbabilistic report)]
        <> [ managementText lang $
                ForecastShortfallLine
                    (groupDigits (frFloor report))
                    (percentText (toRational probability))
           | Just probability <- [frShortfallProbability report]
           ]


warningNotes :: Language -> ForecastReport -> [Text]
warningNotes lang = map (forecastWarningText lang) . frWarnings


-- | 予測に加えた予定を、出どころごとに。
plannedNotes :: Language -> ForecastReport -> [Text]
plannedNotes lang report
    | null (frPlanned report) = []
    | otherwise =
        managementText lang ForecastPlannedTitle
            : [ managementText lang (ForecastPlannedLine (prName row) (prCount row) (groupDigits (prTotal row)))
              | row <- frPlanned report
              ]


modelNotes :: Language -> ModelReport -> [Text]
modelNotes lang model =
    [ managementText lang $
        ForecastModelLine
            (modelName lang (mrKind model))
            (maybe (managementText lang CommonNoValue) T.show (mrTrainingFrom model))
            (maybe (managementText lang CommonNoValue) T.show (mrTrainingTo model))
            (mrTrainingCount model)
    , case (mrBacktestMae model, mrBaselineMae model) of
        (Just maeValue, Just baselineValue) ->
            managementText lang $
                ForecastBacktestLine
                    (groupDigits (round maeValue))
                    (groupDigits (round baselineValue))
                    ( maybe
                        (managementText lang CommonNoValue)
                        (percentText . toRational)
                        (mrCoverage model)
                    )
        _ -> managementText lang ForecastBacktestNone
    , case mrAdoptable model of
        Just True -> managementText lang ForecastAdoptableYes
        Just False -> managementText lang ForecastAdoptableNo
        Nothing -> managementText lang ForecastAdoptableUnknown
    , assumptionText lang (mrKind model)
    ]
        <> map (forecastWarningText lang) (mrWarnings model)


modelName :: Language -> ModelKind -> Text
modelName lang = \case
    SurvivalModel -> managementText lang ForecastModelSurvival
    HierarchicalModel -> managementText lang ForecastModelHierarchical
    BstsModel -> managementText lang ForecastModelBsts


assumptionText :: Language -> ModelKind -> Text
assumptionText lang = \case
    SurvivalModel -> managementText lang ForecastAssumptionSurvival
    HierarchicalModel -> managementText lang ForecastAssumptionHierarchical
    BstsModel -> managementText lang ForecastAssumptionBsts


counterpartyNotes :: Language -> ForecastReport -> [Text]
counterpartyNotes lang report
    | null (frCounterpartyEffects report) = []
    | otherwise =
        managementText lang ForecastCounterpartyTitle
            : [ managementText lang $
                    ForecastCounterpartyLine
                        (ceName effect)
                        (decimalText (ceExpectedDays effect))
                        (percentText (toRational (ceDelayProbability effect)))
                        (maybe (managementText lang CommonNoValue) decimalText (ceObservedDays effect))
                        (ceCount effect)
              | effect <- frCounterpartyEffects report
              ]


forecastWarningText :: Language -> ForecastReportWarning -> Text
forecastWarningText lang = \case
    InsufficientSettledWarning count -> managementText lang (ForecastWarnInsufficient count)
    SparseCounterpartyWarning counterparty count ->
        managementText lang (ForecastWarnSparse counterparty count)
    SparseSegmentWarning segment count -> managementText lang (ForecastWarnSparseSegment segment count)
    ModelFitFailedWarning -> managementText lang ForecastWarnFitFailed
    ScheduledFlowsExcludedWarning -> managementText lang ForecastWarnScheduledExcluded
    PastPlannedWarning name count -> managementText lang (ForecastWarnPastPlanned name count)
    AmountUndecidedWarning name count -> managementText lang (ForecastWarnAmountUndecided name count)
    UnlinkedPaymentWarning name -> managementText lang (ForecastWarnUnlinkedPayment name)
    ScheduleUnavailableWarning name -> managementText lang (ForecastWarnScheduleUnavailable name)
    OtherCurrencyWarning name -> managementText lang (ForecastWarnOtherCurrency name)
    HierarchicalReferenceOnlyWarning -> managementText lang ForecastWarnHierarchicalReference
    BstsInsufficientWarning count -> managementText lang (ForecastWarnBstsInsufficient count)
    NoOpenItemsWarning -> managementText lang ForecastWarnNoOpenItems


detailNotes :: Language -> ForecastReport -> [Text]
detailNotes lang report
    | null (frDetail report) = []
    | otherwise =
        managementText lang ForecastDetailTitle
            : [detailText lang kind value | (kind, value) <- frDetail report]


detailText :: Language -> DetailKind -> Double -> Text
detailText lang kind value = case kind of
    SigmaDetail -> managementText lang (ForecastDetailSigma (decimalText value))
    DrawsDetail -> managementText lang (ForecastDetailDraws (groupDigits (round value)))
    RunsDetail -> managementText lang (ForecastDetailRuns (groupDigits (round value)))
    LogLikelihoodDetail -> managementText lang (ForecastDetailLogLikelihood (decimalText value))
