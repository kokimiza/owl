{- | プレゼンター：出力ウィザード。

提出先・目的、対象期間、保存場所、書き出す前の確認（範囲・件数・
欠落・要確認・平文であること）を、実際に組み立てた文書から示す。
-}
module Interface.Presenter.Export.Wizard
    ( WizardScreen (..)
    , presentWizard
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book (BookState)
import Interface.Catalog.Export.Wizard (WizardText (..), wizardText)
import Interface.Catalog.Keys (hintParts, wizardKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (fullWidthColon, japaneseListSeparator)
import Interface.Controller.Export.Wizard
    ( ExportPeriodChoice (..)
    , ExportPurpose (..)
    , WizardState (..)
    , scopeFor
    , wizardDocument
    )
import Interface.Controller.Keys (keyHints)
import Interface.Presenter.Export.Export (presentOmission)
import Query.Export
    ( ExportDocument (..)
    , ExportScope (..)
    , needsReviewItems
    )
import Query.Traceability (TraceProjection)


data WizardScreen = WizardScreen {
    wzTitle :: Text
    , wzRows :: [Text]
    , wzPreviewTitle :: Text
    , wzPreview :: [Text]
    , wzHelp :: [Text]
    , wzCanWrite :: Bool
    , wzDocument :: Maybe ExportDocument
    }
    deriving stock (Eq, Show)


presentWizard
    :: Language
    -> Day
    -> WizardState
    -> Text
    -> Maybe TraceProjection
    -> BookState
    -> WizardScreen
presentWizard lang today state destination projection bookState =
    WizardScreen
        (say Title)
        [ say PurposeLabel <> colon <> purposeLabel
        , say PeriodLabel <> colon <> periodLabel
        , say DestinationLabel <> colon <> destination
        , say ConfirmLabel
        ]
        (say PreviewTitle)
        preview
        (hintParts (keyHints (wizardKeys lang)))
        canWrite
        document
    where
        say = wizardText lang
        colon = fullWidthColon
        purposeLabel = say $ case wzPurpose state of
            ForAdvisor -> PurposeAdvisor
            ForInspection -> PurposeInspection
            ForInternal -> PurposeInternal
            ForReport -> PurposeReport
            ForOtherSystem -> PurposeOther
        periodLabel = say $ case wzPeriod state of
            AllPeriod -> PeriodAll
            ThisMonth -> PeriodThisMonth
            LastMonth -> PeriodLastMonth
            ThisYear -> PeriodThisYear
        scope = scopeFor today (wzPeriod state)
        rangeLine = case (scopeFrom scope, scopeTo scope) of
            (Just from, Just to) -> say (Range (T.show from) (T.show to))
            _ -> say RangeAll
        built = wizardDocument state today projection bookState
        document = either (const Nothing) Just built
        canWrite = either (const False) (const True) built
        preview = case built of
            Left err ->
                [rangeLine, say (CannotWrite (T.show err)), say Plaintext]
            Right doc ->
                rangeLine
                    : [say (Rows count) | Just count <- [documentRows doc]]
                        <> [ if null (documentOmissions doc)
                                then say MissingNone
                                else
                                    say
                                        ( Missing
                                            ( T.intercalate
                                                japaneseListSeparator
                                                (map (presentOmission lang) (documentOmissions doc))
                                            )
                                        )
                           , say (NeedsReview (length (needsReviewItems scope bookState)))
                           , say Plaintext
                           , say DestinationHint
                           , say ConfirmHint
                           ]
