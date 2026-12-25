{-# LANGUAGE TemplateHaskell #-}

-- | 文言：記録の間の関係（正本は @messages/traceability/explain/relation/@）。
module Interface.Catalog.Traceability.Explain.Relation
    ( relationEvidencedByText
    , relationObservedFromText
    , relationIdentifiesText
    , relationDuplicateOfText
    , relationDerivedFromText
    , relationRecognizesText
    , relationMeasuresText
    , relationSettlesText
    , relationReturnsText
    , relationRefundsText
    , relationRelatedToText
    , relationModifiesText
    , relationAllocatesText
    , relationClearsText
    , relationReconcilesWithText
    , relationTakesBackText
    , relationReversesText
    , relationCorrectsText
    , relationSupersedesText
    , relationContributesToText
    , relationAppliesPolicyText
    , relationBelongsToText
    , relationPostsToText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/relation"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


relationEvidencedByText :: Language -> Text
relationEvidencedByText lang = relationEvidencedBy (localeOf lang)


relationObservedFromText :: Language -> Text
relationObservedFromText lang = relationObservedFrom (localeOf lang)


relationIdentifiesText :: Language -> Text
relationIdentifiesText lang = relationIdentifies (localeOf lang)


relationDuplicateOfText :: Language -> Text
relationDuplicateOfText lang = relationDuplicateOf (localeOf lang)


relationDerivedFromText :: Language -> Text
relationDerivedFromText lang = relationDerivedFrom (localeOf lang)


relationRecognizesText :: Language -> Text
relationRecognizesText lang = relationRecognizes (localeOf lang)


relationMeasuresText :: Language -> Text
relationMeasuresText lang = relationMeasures (localeOf lang)


relationSettlesText :: Language -> Text
relationSettlesText lang = relationSettles (localeOf lang)


relationReturnsText :: Language -> Text
relationReturnsText lang = relationReturns (localeOf lang)


relationRefundsText :: Language -> Text
relationRefundsText lang = relationRefunds (localeOf lang)


relationRelatedToText :: Language -> Text
relationRelatedToText lang = relationRelatedTo (localeOf lang)


relationModifiesText :: Language -> Text
relationModifiesText lang = relationModifies (localeOf lang)


relationAllocatesText :: Language -> Text
relationAllocatesText lang = relationAllocates (localeOf lang)


relationClearsText :: Language -> Text
relationClearsText lang = relationClears (localeOf lang)


relationReconcilesWithText :: Language -> Text
relationReconcilesWithText lang = relationReconcilesWith (localeOf lang)


relationTakesBackText :: Language -> Text
relationTakesBackText lang = relationTakesBack (localeOf lang)


relationReversesText :: Language -> Text
relationReversesText lang = relationReverses (localeOf lang)


relationCorrectsText :: Language -> Text
relationCorrectsText lang = relationCorrects (localeOf lang)


relationSupersedesText :: Language -> Text
relationSupersedesText lang = relationSupersedes (localeOf lang)


relationContributesToText :: Language -> Text
relationContributesToText lang = relationContributesTo (localeOf lang)


relationAppliesPolicyText :: Language -> Text
relationAppliesPolicyText lang = relationAppliesPolicy (localeOf lang)


relationBelongsToText :: Language -> Text
relationBelongsToText lang = relationBelongsTo (localeOf lang)


relationPostsToText :: Language -> Text
relationPostsToText lang = relationPostsTo (localeOf lang)
