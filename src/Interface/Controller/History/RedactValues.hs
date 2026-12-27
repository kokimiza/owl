{- | 記録した自由記述の値の一覧と抹消の入口（@owl redact@、設計書 9.15.3）。

帳簿を開き、記録に関わる Tx の値を示すか、選んだ値の抹消を宣言する。@--yes@ がなければ何も変えない。
-}
module Interface.Controller.History.RedactValues
    ( runRedaction
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.List.NonEmpty qualified as NE

import Application.Command.Error (AppError (InvalidRequest))
import Application.Port.Resolve.Reference (resolveTxId)
import Domain.Book (bookTransactionIds)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Redaction (RedactionText (NoBookText), redactionText)
import Interface.Catalog.Language (Language)
import Interface.Cli (RedactionAction (..), Subject)
import Interface.Controller.Subject (openBookAs)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (labelsFor, plainLabels, presentFailure)
import Interface.Presenter.History.Log (presentLogError)
import Interface.Presenter.History.RedactValues
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.Log (LogEntry (..), transactionLog)


runRedaction :: Language -> Subject -> KeyStore -> UUID -> FilePath -> RedactionAction -> IO Outcome
runRedaction lang subject keys peer root action =
    openBookAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [redactionText lang NoBookText]) 4)
            | otherwise -> run lang book action


run :: Language -> OpenBook -> RedactionAction -> IO Outcome
run lang book = \case
    ListPendingAction -> presentPending lang (openedState book) <$> pendingRedactions book
    ListValuesAction target ->
        pure case transactionLog (openedAuthors book) (Just target) (openedTxHistory book) of
            Left e -> Outcome (Notice Failed [presentLogError lang known e]) 1
            Right entries -> presentValues lang known (concatMap (recordedValues book . logTx) entries)
    RedactValuesAction target numbers reason confirmed ->
        case resolveTxId known target of
            Left problems -> pure (refused (Refused (InvalidRequest problems)))
            Right tx -> case traverse (numbered (recordedValues book tx)) numbers of
                Left missing -> pure (presentUnknownNumber lang known tx missing)
                Right selected -> erase selected reason confirmed
    where
        known = bookTransactionIds (openedState book)
        refused e =
            Outcome (withLines (retentionLines lang e) (presentFailure lang (labelsFor (openedState book)) e)) 1
        withLines extra notice = notice {noticeLines = noticeLines notice <> extra}
        numbered values n = maybe (Left n) Right (lookup n [(recordedNumber v, v) | v <- values])
        erase :: NonEmpty RecordedValue -> Text -> Bool -> IO Outcome
        erase selected reason confirmed =
            redactRecordedValues book confirmed selected reason >>= \case
                Left e -> pure (refused e)
                Right ValuesPlanned -> pure (presentPlan lang known selected (sameTexts book selected))
                Right (ValuesErased after holds) -> pure (presentErased lang (openedState after) (NE.length selected) holds)
                Right (ErasurePending e) ->
                    pure (presentErasurePending lang (noticeLines (presentFailure lang plainLabels (NotSaved e))))
