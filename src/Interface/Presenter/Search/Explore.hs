{- | 探索検索の結果の表示（FR-SRH-001・002・006・007）。近似であることと、索引の鮮度（いま作り直したこと・対象の件数）を
必ず先に示す。候補は記録の種別・帳簿内で一意な短縮 ID・類似度・テキストの冒頭の一行で示す。
-}
module Interface.Presenter.Search.Explore
    ( Freshness (..)
    , presentExplore
    , presentUnavailable
    , presentQueryError
    , presentIndexing
    , presentNotReady
    )
where

import Data.Char (isControl)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEntryIn, displayEvidenceIn)
import Domain.Book (BookState, bookEvidence, bookLedger)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Search.Explore
import Interface.Presenter.Activity (ActivityRow (..))
import Interface.Presenter.Network.Pulse (spinner)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ExploratorySearch


-- | 索引の鮮度（FR-SRH-006）：いま作り直した（@owl explore@）か、帳簿の現在の射影を反映している（画面）か。
data Freshness = RebuiltNow | Reflecting
    deriving stock (Eq, Show)


presentExplore :: Language -> Freshness -> BookState -> ExploreView -> [Text]
presentExplore lang freshness state view =
    approximateText lang
        : fresh lang (exploreCovered view)
        : case exploreHits view of
            [] -> [noHitsText lang]
            hits -> map hit hits
    where
        hit h =
            T.unwords
                [ kind (documentKey (hitDocument h))
                , scoreLabelText lang
                , T.show (fromIntegral (round (hitScore h * 1000) :: Integer) / (1000 :: Double))
                , headline (documentText (hitDocument h))
                ]
        kind = \case
            EvidenceKey i -> T.unwords [evidenceLabelText lang, displayEvidenceIn (bookEvidence state) i]
            JournalKey i -> T.unwords [journalLabelText lang, displayEntryIn (bookLedger state) i]
        headline t = case T.lines t of
            first : _ -> T.take 60 (T.filter (not . isControl) first)
            [] -> T.empty
        fresh = case freshness of
            RebuiltNow -> rebuiltText
            Reflecting -> currentText


-- | 右下に出す索引の準備の進み具合（FR-SRH-013）：スピナーのコマ @frame@、索引に加えた件数と対象の件数。
presentIndexing :: Language -> Int -> Int -> Int -> ActivityRow
presentIndexing lang frame indexed total = ActivityRow (spinner frame) (preparingText lang indexed total)


-- | 準備の途中で探索検索の画面を開こうとしたときの知らせ。
presentNotReady :: Language -> Int -> Int -> Notice
presentNotReady lang indexed total = Notice Failed [notReadyText lang indexed total]


-- | 探索検索だけが使えない理由と、記帳・法定検索は使えること。
presentUnavailable :: Language -> ExploreUnavailable -> [Text]
presentUnavailable lang why = [reason, stillWorksText lang]
    where
        reason = case why of
            SearchMissing -> missingText lang
            SearchUntrusted -> untrustedText lang
            SearchStopped -> stoppedText lang
            SearchRejected _ -> rejectedText lang


presentQueryError :: Language -> QueryError -> Text
presentQueryError lang = \case
    EmptyQuery -> emptyQueryText lang
    QueryTooLong -> queryTooLongText lang maxQueryBytes
    QueryHasControlCharacter -> queryControlText lang
    LimitOutOfRange -> limitRangeText lang maxLimit
