-- | 法定保存の出力
module Query.Export.Preservation
    ( preservationValue
    , classificationValue
    , obligationValue
    , retentionRecordValue
    , preservationRecordValue
    , declarationValue
    , complianceValue
    , complianceResultCode
    )
where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Actor (subjectNameIn)
import Domain.Book (BookState, bookActors, bookPreservation)
import Domain.LegalRule (Condition (..), ruleSetVersionText)
import Domain.Preservation
    ( Classification (..)
    , ComplianceAssessment (..)
    , ComplianceResult (..)
    , ObligationInput (..)
    , ObligationStatus (..)
    , PracticeDeclaration (..)
    , PreservationObligation
    , PreservationRecord (..)
    , RetentionRecord (..)
    , allClassifications
    , allComplianceAssessments
    , allDeclarations
    , allObligations
    , allPreservationRecords
    , complianceId
    , obligationCategory
    , obligationEvidence
    , obligationId
    , obligationInput
    , obligationPeriod
    , obligationRetention
    , obligationStatus
    )
import Domain.Preservation.Retention
    ( RetentionComponent (..)
    , RetentionResult (..)
    )
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Shared.Reason (reasonToText)
import Domain.Taxpayer (TaxPeriodId, taxPeriodText)
import Query.Export.Document
import Query.Export.LegalRule
import Query.Export.Value


preservationValue :: BookState -> ExportValue
preservationValue state =
    ValueObject
        [ ("classifications", ValueList (map classificationValue classifications))
        , ("obligations", ValueList (map obligationValue obligations))
        , ("records", ValueList (map (preservationRecordValue state) records))
        , ("declarations", ValueList (map declarationValue declarations))
        , ("assessments", ValueList (map complianceValue assessments))
        ]
    where
        preservation = bookPreservation state
        classifications = allClassifications preservation
        obligations = allObligations preservation
        records = allPreservationRecords preservation
        declarations = allDeclarations preservation
        assessments = allComplianceAssessments preservation


classificationValue :: (Id 'KEvidence, [Classification]) -> ExportValue
classificationValue (evidence, history) =
    ValueObject
        [ ("evidence_id", text (idText evidence))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", text (T.pack (show (classifiedProfile item))))
                    , ("basis", text (T.pack (show (classificationBasis item))))
                    ]
                | item <- history
                ]
            )
        ]


obligationValue :: PreservationObligation -> ExportValue
obligationValue obligation =
    ValueObject
        [ ("id", text (idText (obligationId obligation)))
        , ("evidence_id", text (idText (obligationEvidence obligation)))
        , ("tax_period", text (taxPeriodText (obligationPeriod obligation)))
        , ("category", text (T.pack (show (obligationCategory (obligationInput obligation)))))
        , ("base_day", maybeDay (obligationBaseDay (obligationInput obligation)))
        ,
            ( "status"
            , case obligationStatus obligation of
                ActiveObligation -> statusObject "active" []
                Released reason day refs ->
                    statusObject
                        "released"
                        [ ("reason", text (reasonToText reason))
                        , ("assessed_on", maybeDay (Just day))
                        , ("rules", ValueList (map legalRuleRefValue refs))
                        ]
            )
        ,
            ( "retention_history"
            , ValueList (map retentionRecordValue (toList (obligationRetention obligation)))
            )
        ]


retentionRecordValue :: RetentionRecord -> ExportValue
retentionRecordValue record =
    ValueObject
        [ ("rule_set_version", text (ruleSetVersionText (recordedRuleSet record)))
        , ("reason", maybeText (reasonToText <$> recordedReason record))
        ,
            ( "components"
            , ValueList
                [ ValueObject
                    [ ("from", text (dayText (componentStart component)))
                    , ("until", text (dayText (componentUntil component)))
                    , ("basis", legalRuleRefValue (componentBasis component))
                    ]
                | component <- retentionComponents (recordedResult record)
                ]
            )
        ,
            ( "gaps"
            , ValueList (map (text . T.pack . show) (retentionGaps (recordedResult record)))
            )
        ]


preservationRecordValue :: BookState -> PreservationRecord -> ExportValue
preservationRecordValue state record =
    ValueObject
        [ ("id", text (idText (recordId record)))
        , ("evidence_id", text (idText (recordEvidence record)))
        , ("obligation_id", maybeText (idText <$> recordObligation record))
        , ("measure", text (T.pack (show (recordMeasure record))))
        , ("performed_at", text (T.show (recordPerformedAt record)))
        , ("performed_by", text (subjectNameIn (bookActors state) (recordPerformedBy record)))
        , ("detail", text (recordDetail record))
        , ("location_id", maybeText (idText <$> recordLocation record))
        ]


declarationValue :: (TaxPeriodId, [PracticeDeclaration]) -> ExportValue
declarationValue (period, history) =
    ValueObject
        [ ("tax_period", text (taxPeriodText period))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("arrangement", text (T.pack (show (declaredArrangement item))))
                    ,
                        ( "answers"
                        , ValueList
                            [ ValueObject
                                [ ("condition", text condition)
                                , ("answer", ValueBool answer)
                                ]
                            | (Condition condition, answer) <- Map.toList (declaredAnswers item)
                            ]
                        )
                    ]
                | item <- history
                ]
            )
        ]


complianceValue :: ComplianceAssessment -> ExportValue
complianceValue assessment =
    ValueObject
        [ ("id", text (idText (complianceId assessment)))
        , ("evidence_id", text (idText (complianceEvidence assessment)))
        , ("result", text (complianceResultCode (complianceResult assessment)))
        , ("rules", ValueList (map legalRuleRefValue (complianceRules assessment)))
        ,
            ( "rule_set_version"
            , maybeText (ruleSetVersionText <$> complianceRuleSet assessment)
            )
        , ("findings", ValueList (map (text . T.pack . show) (complianceFindings assessment)))
        , ("evaluated_at", text (T.show (complianceEvaluatedAt assessment)))
        , ("supersedes", maybeText (idText <$> complianceSupersedes assessment))
        ]


complianceResultCode :: ComplianceResult -> Text
complianceResultCode = \case
    Compliant -> "compliant"
    PartiallyCompliant -> "partially-compliant"
    NonCompliant -> "non-compliant"
    NotApplicable -> "not-applicable"
    NeedsReview -> "needs-review"
    NotEvaluated -> "not-evaluated"
    NotJudged -> "not-judged"
