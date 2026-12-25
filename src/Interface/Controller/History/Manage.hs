{- | 変更履歴・ラベル・差分の入口（@owl log@・@owl label@・@owl diff@、設計書 6.14、FR-HIS-001・FR-VER-001）。

帳簿を開き、読み取りモデルを照会して示す。ラベルの付与はユースケースに任せる。
日時だけの参照（@\@YYYY-MM-DD@）はこの端末のタイムゾーンで読む。業務規則は持たない。
-}
module Interface.Controller.History.Manage
    ( runHistory
    , recordedLines
    )
where

import Data.Bifunctor (bimap)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime
    ( TimeZone
    , getTimeZone
    , getZonedTime
    , localDay
    , zonedTimeToLocalTime
    , zonedTimeZone
    )
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.History.AttachLabel (attachLabel)
import Application.Port.History.AttachLabel (AttachLabelRequest (..))
import Domain.Book (bookLabels, bookTransactionIds)
import Domain.Book.Transaction (TxHeader (txId))
import Domain.Label (allLabels)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.History (HistoryText (NoBook), historyText)
import Interface.Catalog.Language (Language)
import Interface.Cli (HistoryAction (..), Subject)
import Interface.Controller.Sandbox.Working (framed)
import Interface.Controller.Subject (openAs)
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.History.Diff (presentDiff, presentDiffError)
import Interface.Presenter.History.Label (presentAttached, presentLabels)
import Interface.Presenter.History.Log
    ( LogFormat
    , logFormat
    , presentEntry
    , presentLog
    , presentLogError
    , presentReferenceError
    )
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ActorView (subjectView)
import Query.Diff (semanticDiff)
import Query.Log (LogEntry, mentionedIds, transactionLog)
import Query.Reference (resolveReference)


runHistory :: Language -> Subject -> KeyStore -> UUID -> FilePath -> HistoryAction -> IO Outcome
runHistory lang subject keys peer root action =
    openAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [historyText lang NoBook]) 4)
            | otherwise -> framed lang book (run lang book action)


run :: Language -> OpenBook -> HistoryAction -> IO Outcome
run lang book = \case
    LogAction target -> do
        zone <- getCurrentTime >>= getTimeZone
        pure (either (failed . pure) success (logLines presentLog lang zone book target))
    LabelListAction -> pure (success (presentLabels lang known (allLabels (bookLabels state))))
    LabelAttachAction name tx ->
        runUseCase book (\env s -> attachLabel env s (AttachLabelRequest name tx)) >>= \case
            Left failure -> pure (Outcome (presentFailure lang (labelsFor state) failure) 1)
            Right (_, response) -> pure (success (presentAttached lang response))
    DiffAction from to asOfInput -> do
        now <- getZonedTime
        let
            asOf = fromMaybe (localDay (zonedTimeToLocalTime now)) asOfInput
            resolve = resolveReference (zonedTimeZone now) history
        pure case (,) <$> resolve from <*> traverse resolve to of
            Left e -> failed [presentReferenceError lang known e]
            Right (a, b) ->
                either
                    (failed . pure . presentDiffError lang known)
                    ( success
                        . presentDiff
                            lang
                            ( logFormat
                                (zonedTimeZone now)
                                known
                                (mentionedIds history)
                                (subjectText lang . subjectView (openedState book))
                            )
                            from
                            to
                            (T.show asOf)
                    )
                    (semanticDiff asOf history a b)
    where
        state = openedState book
        history = openedTxHistory book
        known = bookTransactionIds state
        success shown = Outcome (Notice Succeeded shown) 0
        failed shown = Outcome (Notice Failed shown) 1


-- | 変更履歴の行（全部か、識別子を指定した分）。
logLines
    :: (Language -> LogFormat -> [LogEntry] -> [Text])
    -> Language
    -> TimeZone
    -> OpenBook
    -> Maybe Text
    -> Either Text [Text]
logLines present lang zone book target =
    bimap
        (presentLogError lang known)
        ( present
            lang
            (logFormat zone known (mentionedIds history) (subjectText lang . subjectView (openedState book)))
        )
        (transactionLog (openedAuthors book) target history)
    where
        history = openedTxHistory book
        known = map (txId . fst) history


-- | 一つの Tx の記録：いつ・誰が・何を・なぜ。
recordedLines :: Language -> TimeZone -> OpenBook -> Id 'KTx -> [Text]
recordedLines lang zone book (Id tx) = either pure id (logLines entryOnly lang zone book (Just (UUID.toText tx)))
    where
        entryOnly said = foldMap . presentEntry said
