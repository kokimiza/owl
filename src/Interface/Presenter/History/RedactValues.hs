-- | 記録した自由記述の値の一覧と抹消の表示（@owl redact@、設計書 9.15.3）。
module Interface.Presenter.History.RedactValues
    ( presentValues
    , presentUnknownNumber
    , presentPlan
    , presentErased
    , presentPending
    , presentErasurePending
    , retentionLines
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Error (AppError (..))
import Domain.Book (BookError (BookRedactionError), BookState)
import Domain.Preservation (BooksRetention (..))
import Domain.Redaction (RedactionError (BooksStillRetained), ValueNature (..), redactableFields)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Infrastructure.OpenBook (ErasureHold, Failure (..), PendingRedaction, RecordedValue (..))
import Interface.Catalog.Cli.Redaction
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.History.PendingRedaction
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- | @known@ は帳簿の全 Tx（短縮 ID を帳簿内で一意にするため）。
presentValues :: Language -> [Id 'KTx] -> [RecordedValue] -> Outcome
presentValues lang known values = Outcome (Notice Succeeded shown) 0
    where
        shown = case values of
            [] -> [redactionText lang NoValuesText]
            _ -> valueLines lang known values <> [redactionText lang HowToEraseText]


valueLines :: Language -> [Id 'KTx] -> [RecordedValue] -> [Text]
valueLines lang known = map line
    where
        say = redactionText lang
        short = displayIdAmong known
        line v =
            say
                ( ValueLineText
                    (short (recordedIn v))
                    (recordedNumber v)
                    (recordedField v)
                    (say (natureText (recordedField v)))
                    (maybe (say ErasedText) T.strip (recordedText v))
                )
        natureText field = case Map.lookup field redactableFields of
            Just SideNote -> SideNoteText
            _ -> BookEntryText


presentUnknownNumber :: Language -> [Id 'KTx] -> Id 'KTx -> Int -> Outcome
presentUnknownNumber lang known tx n =
    Outcome (Notice Failed [redactionText lang (UnknownNumberText (displayIdAmong known tx) n)]) 1


-- | 確認の前に、対象と、同じ文字列を持つほかの記録と、消えない写しを示す（終了コード 5）。
presentPlan :: Language -> [Id 'KTx] -> NonEmpty RecordedValue -> [RecordedValue] -> Outcome
presentPlan lang known selected others =
    Outcome
        ( Notice
            Failed
            ( [say PlannedText]
                <> valueLines lang known (NE.toList selected)
                <> [say SideNoteWarningText | any isNote selected]
                <> concat [say SameTextText : valueLines lang known others | not (null others)]
                <> [say LimitsText, say NeedsConfirmationText]
            )
        )
        5
    where
        say = redactionText lang
        isNote v = Map.lookup (recordedField v) redactableFields == Just SideNote


presentErased :: Language -> BookState -> Int -> [ErasureHold] -> Outcome
presentErased lang state n holds = Outcome (Notice Succeeded (outcome <> [redactionText lang LimitsText])) 0
    where
        outcome = case holds of
            [] -> [redactionText lang (DeclaredText n)]
            _ -> redactionText lang WaitingFileText : holdLines lang state holds


-- | 実体をまだ消していない抹消の一覧（@owl redact --pending@）。
presentPending :: Language -> BookState -> [(PendingRedaction, [ErasureHold])] -> Outcome
presentPending lang state waiting = Outcome (Notice Succeeded shown) 0
    where
        shown
            | null waiting = [redactionText lang NoneWaitingText]
            | otherwise = pendingLines lang state waiting


presentErasurePending :: Language -> [Text] -> Outcome
presentErasurePending lang problem = Outcome (Notice Failed (redactionText lang PendingText : problem)) 4


-- | 帳簿の保存期間による拒否の説明（いつまで保存が必要か）。
retentionLines :: Language -> Failure -> [Text]
retentionLines lang = \case
    Refused (Rejected errors) ->
        [ redactionText lang case retention of
            BooksRetainedUntil until' -> RetainedUntilText n (T.show day) (T.show until')
            _ -> RetentionUnknownText n (T.show day)
        | BookRedactionError (BooksStillRetained n day retention) <- errors
        ]
    _ -> []
