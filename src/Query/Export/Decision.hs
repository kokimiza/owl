-- | 会計判断の出力
module Query.Export.Decision
    ( statedReasonValue
    , decisionReasonText
    , decisionValue
    , decisionKindCode
    , treatmentCode
    , decisionStatusCode
    , decisionDetailValue
    , decisionStatusValue
    , calculationValue
    , roundingValue
    )
where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Actor (subjectNameIn)
import Domain.Book (BookState, bookActors)
import Domain.Decision
    ( AccountingDecision
    , Calculation (..)
    , DecisionInput (..)
    , DecisionKind (Estimate, Measurement, NonRecognition, Recognition, Settlement)
    , DecisionReason (..)
    , DecisionStatus
    , decisionBasedOn
    , decisionId
    , decisionInput
    , decisionPolicy
    , decisionReason
    , decisionStatus
    )
import Domain.Policy (Treatment (..))
import Domain.Shared.Id (displayPolicyRef)
import Domain.Shared.Money (RoundingResult (..))
import Domain.Shared.Reason (reasonToText)
import Query.Export.Document
import Query.Export.Node
import Query.Export.Value
import Query.Traceability (NodeRef (..))

import Domain.Decision qualified as Decision


{- | 利用者が書いた判断の理由。方針の定型の処理なら null（方針と処理は "policy"・"treatment" に示す）。
書き出しは言語に依らない値なので、定型の処理の説明の文を作らない。
-}
statedReasonValue :: AccountingDecision -> ExportValue
statedReasonValue decision = case decisionReason decision of
    StatedReason reason -> text (reasonToText reason)
    PolicyRoutine -> ValueNull


-- | 相談用の資料（日本語だけ）の判断の根拠。定型の処理は方針と処理の符号で示す。
decisionReasonText :: AccountingDecision -> Text
decisionReasonText decision = case decisionReason decision of
    StatedReason reason -> reasonToText reason
    PolicyRoutine ->
        maybe "" ((<> " の定型の処理：") . displayPolicyRef) (decisionPolicy decision)
            <> treatmentCode (inputTreatment (decisionInput decision))


decisionValue :: AccountingDecision -> ExportValue
decisionValue decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", statedReasonValue decision)
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", text (decisionStatusCode (decisionStatus decision)))
        ]
    where
        input = decisionInput decision


decisionKindCode :: DecisionKind -> Text
decisionKindCode = \case
    Recognition -> "recognition"
    NonRecognition -> "non-recognition"
    Measurement -> "measurement"
    Decision.Classification -> "classification"
    Estimate -> "estimate"
    Settlement -> "settlement"


treatmentCode :: Treatment -> Text
treatmentCode = \case
    OtherTreatment other -> "other:" <> other
    treatment -> T.toLower (T.pack (show treatment))


decisionStatusCode :: DecisionStatus -> Text
decisionStatusCode = \case
    Decision.Proposed -> "proposed"
    Decision.Confirmed -> "confirmed"
    Decision.Superseded _ _ -> "superseded"
    Decision.Withdrawn _ -> "withdrawn"


decisionDetailValue :: BookState -> AccountingDecision -> ExportValue
decisionDetailValue state decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", statedReasonValue decision)
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", decisionStatusValue (decisionStatus decision))
        , ("actor", text (subjectNameIn (bookActors state) (inputActor input)))
        , ("manual", ValueBool (inputManual input))
        , ("subjects", ValueList (map (text . nodeRefId . EntityNode) (toList (inputSubjects input))))
        ,
            ( "based_on"
            , ValueList
                [ ValueObject
                    [("fact_id", text (idText fact)), ("revision", integer revision)]
                | (fact, revision) <- Map.toList (decisionBasedOn decision)
                ]
            )
        ,
            ( "basis_facts"
            , ValueList
                [ ValueObject [("name", text key), ("value", text value)]
                | (key, value) <- inputBasisFacts input
                ]
            )
        , ("calculation", maybe ValueNull calculationValue (inputCalculation input))
        ]
    where
        input = decisionInput decision


decisionStatusValue :: DecisionStatus -> ExportValue
decisionStatusValue = \case
    Decision.Proposed -> statusObject "proposed" []
    Decision.Confirmed -> statusObject "confirmed" []
    Decision.Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]
    Decision.Withdrawn reason ->
        statusObject "withdrawn" [("reason", text (reasonToText reason))]


calculationValue :: Calculation -> ExportValue
calculationValue calculation =
    ValueObject
        [ ("method", text (calculationMethod calculation))
        ,
            ( "inputs"
            , ValueList
                [ ValueObject [("name", text key), ("value", text (rationalText value))]
                | (key, value) <- calculationInputs calculation
                ]
            )
        , ("steps", ValueList (map text (calculationSteps calculation)))
        , ("result_minor", text (moneyMinor (calculationResult calculation)))
        , ("currency", text (currencyText (calculationResult calculation)))
        , ("rounding", maybe ValueNull roundingValue (calculationRounding calculation))
        ]


roundingValue :: RoundingResult -> ExportValue
roundingValue rounding =
    ValueObject
        [ ("exact", text (rationalText (exact rounding)))
        , ("rounded_minor", text (T.show (rounded rounding)))
        , ("method", text (T.pack (show (method rounding))))
        ]
