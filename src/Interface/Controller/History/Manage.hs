{- | 変更履歴・ラベル・差分の入口（@owl log@・@owl label@・@owl diff@、設計書 6.14、FR-HIS-001・FR-VER-001）。

帳簿を開き、読み取りモデルを照会して示す。ラベルの付与はユースケースに任せる。
日時だけの参照（@\@YYYY-MM-DD@）はこの端末のタイムゾーンで読む。業務規則は持たない。
-}
module Interface.Controller.History.Manage
    ( runHistory
    )
where

import Data.Maybe (fromMaybe, isNothing)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime
    ( getTimeZone
    , getZonedTime
    , localDay
    , zonedTimeToLocalTime
    , zonedTimeZone
    )
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Application.Command.History.AttachLabel (attachLabel)
import Application.Port.History.AttachLabel (AttachLabelRequest (..))
import Domain.Book (bookLabels, bookTransactionIds)
import Domain.Label (allLabels)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.History (HistoryText (NoBook), historyText)
import Interface.Catalog.Language (Language)
import Interface.Cli (HistoryAction (..), Subject)
import Interface.Controller.Subject (openAs)
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.History.Diff (presentDiff, presentDiffError)
import Interface.Presenter.History.Label (presentAttached, presentLabels)
import Interface.Presenter.History.Log
    ( logFormat
    , presentLog
    , presentLogError
    , presentReferenceError
    )
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ActorView (subjectView)
import Query.Diff (semanticDiff)
import Query.Log (mentionedIds, transactionLog)
import Query.Reference (resolveReference)


runHistory :: Language -> Subject -> KeyStore -> UUID -> FilePath -> HistoryAction -> IO Outcome
runHistory lang subject keys peer root action =
    openAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [historyText lang NoBook]) 4)
            | otherwise -> run lang book action


run :: Language -> OpenBook -> HistoryAction -> IO Outcome
run lang book = \case
    LogAction target -> do
        zone <- getCurrentTime >>= getTimeZone
        pure
            ( either
                (failed . pure . presentLogError lang known)
                ( success
                    . presentLog
                        lang
                        (logFormat zone known (mentionedIds history) (subjectText lang . subjectView (openedState book)))
                )
                (transactionLog (openedAuthors book) target history)
            )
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
