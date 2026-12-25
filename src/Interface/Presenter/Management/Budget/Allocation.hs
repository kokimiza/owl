-- | 費用配賦のタブ（設計書 6.24.6）。
module Interface.Presenter.Management.Budget.Allocation
    ( allocationScreen
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Management (BasisKind (..))
import Domain.Management.Tags (PeriodKey)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Catalog.Token (japaneseListSeparator, spaceSeparator)
import Interface.Presenter.Management.Budget.Format
import Interface.Presenter.Management.Budget.Screen
import Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , AllocationWarning (..)
    , BasisUnit (..)
    )


-- | @period@ は配賦を計算した月。
allocationScreen
    :: Language -> ManagementScreen -> PeriodKey -> [AllocationReport] -> ManagementScreen
allocationScreen lang screen period reports =
    let
        flatRows =
            [ (report, row)
            | report <- reports
            , row <- alrRows report
            ]
        page =
            filled
                screen
                [ managementText lang $
                    AllocationContext
                        (periodText lang period)
                ]
                ( map
                    (managementText lang)
                    [ AllocationColumnRule
                    , AllocationColumnTarget
                    , AllocationColumnBasis
                    , AllocationColumnAmount
                    , AllocationColumnShare
                    , AllocationColumnRemainder
                    ]
                )
                (map (allocationRow lang) flatRows)
                (map (allocationDetail lang) flatRows)
                ( if null flatRows
                    then Just (managementText lang AllocationEmpty)
                    else Nothing
                )
    in
        page {
            msStacked =
                [ ( managementText lang (AllocationStackedTitle (alrRuleName report))
                  , [ ( managementText lang $
                            AllocationShareLabel
                                (targetName lang row)
                                (maybe (managementText lang CommonNoValue) percentText (alrShare row))
                                (maybe (managementText lang CommonNoValue) groupDigits (alrAmount row))
                      , fromMaybe 0 (alrShare row)
                      )
                    | row <- alrRows report
                    ]
                  )
                | report <- reports
                , any (\row -> alrAmount row /= Nothing) (alrRows report)
                ]
            , msNotes = concatMap (allocationNotes lang) reports
            }


allocationRow :: Language -> (AllocationReport, AllocationRow) -> [Text]
allocationRow lang (report, row) =
    [ alrRuleName report
    , targetName lang row
    , maybe (managementText lang CommonNoValue) rationalText (alrBasisValue row)
        <> spaceSeparator
        <> unitName lang (alrBasisUnit report)
    , maybe (managementText lang CommonNoValue) groupDigits (alrAmount row)
    , maybe (managementText lang CommonNoValue) percentText (alrShare row)
    , if alrRemainderBonus row == Just True
        then managementText lang AllocationRemainderYes
        else managementText lang CommonNoValue
    ]


allocationDetail :: Language -> (AllocationReport, AllocationRow) -> [Text]
allocationDetail lang (report, row) =
    [ managementText lang $
        AllocationDetailBasis
            (maybe (managementText lang CommonNoValue) rationalText (alrBasisValue row))
            (unitName lang (alrBasisUnit report))
            (basisSourceText lang report row)
            (maybe (managementText lang CommonNoValue) (T.show) (alrBasisMeasuredOn row))
    , managementText lang $
        AllocationDetailExact
            (maybe (managementText lang CommonNoValue) rationalText (alrExact row))
            (maybe (managementText lang CommonNoValue) groupDigits (alrAmount row))
            (maybe (managementText lang CommonNoValue) percentText (alrShare row))
    ]


basisSourceText :: Language -> AllocationReport -> AllocationRow -> Text
basisSourceText lang report row = case alrBasisSource row of
    Just source
        | not (T.null source) -> source
    _
        | AllocationBasisDerivedWarning `elem` alrWarnings report ->
            managementText lang AllocationSourceDerived
        | otherwise -> managementText lang AllocationSourceUnknown


allocationNotes :: Language -> AllocationReport -> [Text]
allocationNotes lang report =
    managementText
        lang
        ( AllocationRuleLine
            (alrRuleName report)
            (T.show (alrVersionFrom report))
            (alrVersionCount report)
            (alrSourceAccountCode report <> spaceSeparator <> alrSourceAccountName report)
            ( if T.null (alrSourceLabel report)
                then managementText lang CommonUnassigned
                else alrSourceLabel report
            )
            (groupDigits (alrSourceAmount report))
            (basisName lang (alrBasisKind report))
            (unitName lang (alrBasisUnit report))
        )
        : managementText
            lang
            ( AllocationTotalLine
                (maybe (managementText lang CommonNoValue) groupDigits (alrTotalAllocated report))
                (groupDigits (alrSourceAmount report))
                (balancedText lang (alrBalanced report))
                ( if null (alrRemainderTargets report)
                    then managementText lang CommonNoValue
                    else T.intercalate japaneseListSeparator (alrRemainderTargets report)
                )
            )
        : map (allocationWarningText lang) (alrWarnings report)


allocationWarningText :: Language -> AllocationWarning -> Text
allocationWarningText lang = \case
    AllocationBasisMissingWarning targets ->
        managementText lang (AllocationWarnBasisMissing (T.intercalate japaneseListSeparator targets))
    AllocationSourceNotPositiveWarning amount ->
        managementText lang (AllocationWarnSourceNotPositive (groupDigits amount))
    AllocationRecordedWarning -> managementText lang AllocationWarnRecorded
    AllocationBasisDerivedWarning -> managementText lang AllocationWarnDerived
    AllocationVersionNotEffectiveWarning -> managementText lang AllocationWarnVersionNotEffective


balancedText :: Language -> Maybe Bool -> Text
balancedText lang = \case
    Just True -> managementText lang AllocationBalancedYes
    Just False -> managementText lang AllocationBalancedNo
    Nothing -> managementText lang AllocationBalancedUnknown


targetName :: Language -> AllocationRow -> Text
targetName lang row =
    if T.null (alrTargetLabel row)
        then managementText lang CommonUnassigned
        else alrTargetLabel row


basisName :: Language -> BasisKind -> Text
basisName lang = \case
    AreaBasis -> managementText lang AllocationBasisArea
    HeadcountBasis -> managementText lang AllocationBasisHeadcount
    SalesBasis -> managementText lang AllocationBasisSales
    WorkHoursBasis -> managementText lang AllocationBasisWorkHours
    CustomBasis customName -> managementText lang (AllocationBasisCustom customName)


unitName :: Language -> BasisUnit -> Text
unitName lang = \case
    AreaUnit -> managementText lang AllocationUnitArea
    HeadcountUnit -> managementText lang AllocationUnitHeadcount
    YenUnit -> managementText lang AllocationUnitYen
    HourUnit -> managementText lang AllocationUnitHour
    CustomUnit customName -> customName
