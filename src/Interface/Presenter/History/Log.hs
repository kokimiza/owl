{- | 変更履歴の表示（@owl log@、設計書 6.14.2）。

Tx ごとに、記録日時・利用者・作成した端末・統合や競合の解決であること・親・変更内容・理由・ラベルを示す。
記録日時はこの端末の時刻帯で示し、Tx と記録は帳簿内で一意な短縮 ID で示す（記録は末尾の桁。@owl log@ に渡せる）。
同じ種類の変更は件数にまとめる。参照と履歴の失敗の文言もここで作る（@owl diff@ と共有する）。
-}
module Interface.Presenter.History.Log
    ( LogFormat
    , logFormat
    , formatTx
    , presentLog
    , presentEntry
    , presentLogError
    , presentReferenceError
    , joinTexts
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Time.LocalTime (TimeZone, utcToZonedTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Label (labelNameText)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong, displayRecordAmong)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Cli.History
import Interface.Catalog.Event (eventNameText)
import Interface.Catalog.Language (Language)
import Query.Log (LogEntry (..), LogError (..), TxKind (..))
import Query.Reference (ReferenceError (..))


-- | 表示の形：記録日時を示す時刻帯と、短縮 ID の作り方。一覧の全体で一度だけ作る（短縮 ID の索引を作り直さない）。
data LogFormat = LogFormat {
    formatZone :: TimeZone
    , formatTx :: Id 'KTx -> Text
    -- ^ 帳簿の全 Tx の中で一意な短縮 ID
    , formatRecord :: Maybe Text -> UUID -> Text
    -- ^ 種類の接頭辞と、帳簿の Tx と記録の識別子の中で一意な末尾の桁
    , formatSubject :: Actor -> Text
    -- ^ 記録の主体の名前と、本人確認の段
    }


-- | @known@ は帳簿の全 Tx、@mentioned@ は帳簿の Tx と記録の識別子のすべて（'Query.Log.mentionedIds'）。
logFormat :: TimeZone -> [Id 'KTx] -> [UUID] -> (Actor -> Text) -> LogFormat
logFormat zone known mentioned = LogFormat zone (displayIdAmong known) (displayRecordAmong mentioned)


presentLog :: Language -> LogFormat -> [LogEntry] -> [Text]
presentLog lang format = \case
    [] -> [historyText lang LogEmpty]
    entries -> concatMap (presentEntry lang format) entries <> [historyText lang LogNote]


presentEntry :: Language -> LogFormat -> LogEntry -> [Text]
presentEntry lang format e =
    say
        ( LogHeader
            (short (logTx e))
            (T.pack (iso8601Show (utcToZonedTime (formatZone format) (logRecordedAt e))))
            (formatSubject format (logActor e))
            (maybe (say UnknownPeer) UUID.toText (logPeer e))
        )
        : kindLines
            <> [ say case logParents e of
                    [] -> LogRoot
                    parents -> LogParents (shorts parents)
               , say (LogEvents (joinTexts lang (map counted (tally (logEvents e)))))
               ]
            <> map (say . LogReason . reasonToText) (logReasons e)
            <> [say (LogLabels (joinTexts lang (map labelNameText (logLabels e)))) | not (null (logLabels e))]
            <> [ say (LogRecords (joinTexts lang (map (uncurry (formatRecord format)) (logRecords e))))
               | not (null (logRecords e))
               ]
    where
        say = historyText lang
        short = formatTx format
        shorts = joinTexts lang . map short
        counted (name, n) = case (eventNameText lang name, n) of
            (shown, 1) -> shown
            (shown, _) -> say (LogEventCount shown n)
        kindLines = case logKind e of
            OrdinaryTx -> []
            MergeTx -> [say LogMerge]
            ResolutionTx excluded reason -> [say (LogResolution (shorts excluded) reason)]


presentLogError :: Language -> [Id 'KTx] -> LogError -> Text
presentLogError lang known = \case
    LogLineage _ -> historyText lang LineageText
    UnknownTarget t -> presentReferenceError lang known (UnknownReference t)
    AmbiguousTarget t -> historyText lang (AmbiguousTargetText t)
    MalformedTarget t -> presentReferenceError lang known (MalformedReference t)


presentReferenceError :: Language -> [Id 'KTx] -> ReferenceError -> Text
presentReferenceError lang known = \case
    UnknownReference t -> historyText lang (UnknownReferenceText t)
    AmbiguousReference t candidates ->
        historyText lang (AmbiguousReferenceText t (joinTexts lang (map (displayIdAmong known) candidates)))
    MalformedReference t -> historyText lang (MalformedReferenceText t)


-- | 種類ごとの件数（最初に現れた順）。
tally :: [Text] -> [(Text, Int)]
tally names = [(name, Map.findWithDefault 0 name counts) | name <- nubOrd names]
    where
        counts = Map.fromListWith (+) [(name, 1 :: Int) | name <- names]


joinTexts :: Language -> [Text] -> Text
joinTexts lang = T.intercalate (historyText lang Separator)
