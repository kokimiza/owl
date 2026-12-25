-- | 法令の規則の出力
module Query.Export.LegalRule
    ( legalRuleRefValue
    , reviewStatusCode
    , legalRuleValue
    )
where

import Data.Text (Text)

import Domain.LegalRule
    ( EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleRef (..)
    , ReviewStatus (PrimarySourceChecked)
    , Source (..)
    , ruleIdText
    , ruleVersionNumber
    )
import Query.Export.Document
import Query.Export.Value

import Domain.LegalRule qualified as LegalRule


legalRuleRefValue :: LegalRuleRef -> ExportValue
legalRuleRefValue (LegalRuleRef rule version reviewStatus) =
    ValueObject
        [ ("rule_id", text (ruleIdText rule))
        , ("version", integer (fromIntegral (ruleVersionNumber version)))
        , ("review_status", text (reviewStatusCode reviewStatus))
        ]


reviewStatusCode :: ReviewStatus -> Text
reviewStatusCode = \case
    LegalRule.Draft -> "draft-needs-review"
    PrimarySourceChecked -> "primary-source-checked"


legalRuleValue :: LegalRule -> ExportValue
legalRuleValue rule =
    ValueObject
        [ ("rule_id", text (ruleIdText (ruleId rule)))
        , ("version", integer (fromIntegral (ruleVersionNumber (ruleVersion rule))))
        , ("review_status", text (reviewStatusCode (review rule)))
        , ("effective_from", text (dayText (appliesFrom (effective rule))))
        , ("effective_until", maybeDay (appliesUntil (effective rule)))
        ,
            ( "source"
            , ValueObject
                [ ("authority", text (authority (source rule)))
                , ("title", text (title (source rule)))
                , ("url", text (url (source rule)))
                , ("published_on", text (dayText (publishedOn (source rule))))
                , ("provision", text (provision (source rule)))
                , ("verified_on", maybeDay (verifiedOn (source rule)))
                ]
            )
        ]
