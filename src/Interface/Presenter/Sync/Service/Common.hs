-- | 同期のコマンドの結果の形と、失敗の知らせ（設計書 11.2）。
module Interface.Presenter.Sync.Service.Common
    ( succeeded
    , warned
    , failed
    , instant
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Text qualified as T

import Infrastructure.OpenBook (Failure (NotSaved), SyncFailure (..))
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (StatusText (..), statusText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- * 内部


succeeded, warned :: [Text] -> Outcome
succeeded ls = Outcome (Notice Succeeded ls) 0
warned ls = Outcome (Notice Failed ls) 3


failed :: Language -> SyncFailure -> Outcome
failed lang e = Outcome notice 4
    where
        notice = case e of
            SyncNoBook path -> Notice Failed [noBookText lang (T.pack path)]
            SyncStore reason -> presentFailure lang plainLabels (NotSaved reason)
            AlreadyServing -> Notice Failed [alreadyServingText lang]
            EngineGaveUp stop -> Notice Failed [gaveUpText lang, statusText lang False (Stopped stop)]
            StartUnconfirmed -> Notice Failed [startUnconfirmedText lang]
            StartFailed -> Notice Failed [startFailedText lang]
            StopUnconfirmed -> Notice Failed [stopUnconfirmedText lang]


instant :: UTCTime -> Text
instant = T.pack . iso8601Show
