{- | 探索検索（要件定義 8.31、DEC-041）の読み取り側：最小限の検索用射影と、候補の照合。

探索検索は近似であり、会計上の判断ではない。ここで作る射影だけを shittaka に渡し、shittaka が返した
候補は、同じ射影（＝現在の帳簿）にあるものだけを順序を保って残す。結果やスコアを法定保存の評価・
法定検索（'Query.EvidenceSearch'）に使わない。

射影の範囲（8.31.6 の決定）：

* 証憑：現在の版（差し替え・取り下げでない）の、利用者が確認した記載事項のうち文字のもの
  （取引先名・発行者・受領者）。未確認の抽出値は入れない（法定検索と同じく、未確認の値で補わない）。
* 仕訳：有効な仕訳（転記済みで、取り消されておらず、取消の仕訳でない）の摘要と明細のメモ。

テキストは shittaka の上限に合わせる：改行・タブ以外の制御文字は空白にし、64 KiB を超えれば文字の境目で切る。
空白だけになった記録は入れない。
-}
module Query.ExploratorySearch
    ( DocumentKey (..)
    , SearchDocument (..)
    , documentId
    , projectDocuments
    , searchText
    , ExploreQuery
    , queryText
    , queryLimit
    , QueryError (..)
    , mkExploreQuery
    , ExploreHit (..)
    , ExploreView (..)
    , matchCandidates
    , RejectReason (..)
    , ExploreUnavailable (..)
    , maxDocumentBytes
    , maxQueryBytes
    , maxLimit
    )
where

import Data.Char (isControl, isSpace)
import Data.Maybe (mapMaybe)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState, bookEvidence, bookLedger)
import Domain.Evidence (EvidenceId)
import Domain.Ledger.JournalEntry (EntryId)
import Domain.Shared.Id (Id (..))

import Domain.Evidence qualified as E
import Domain.Ledger.JournalEntry qualified as J


-- | 検索文書の元になった記録。
data DocumentKey
    = EvidenceKey EvidenceId
    | JournalKey EntryId
    deriving stock (Eq, Ord, Show)


-- | shittaka に渡す最小限の射影：記録と、そのテキストだけ。
data SearchDocument = SearchDocument {
    documentKey :: DocumentKey
    , documentText :: Text
    }
    deriving stock (Eq, Show)


-- | IPC で渡す識別子（正式な UUID の文字列）。
documentId :: SearchDocument -> Text
documentId d = case documentKey d of
    EvidenceKey (Id u) -> UUID.toText u
    JournalKey (Id u) -> UUID.toText u


projectDocuments :: BookState -> [SearchDocument]
projectDocuments state = evidence <> journal
    where
        evidence =
            [ SearchDocument (EvidenceKey (E.evidenceId e)) text
            | e <- E.findAllEvidence (bookEvidence state)
            , E.evidenceStatus e == E.Current
            , Just text <- [searchText (mapMaybe (confirmed e) [E.dfCounterpartyName, E.dfIssuer, E.dfRecipient])]
            ]
        confirmed e field = case E.readField field e of
            E.ConfirmedValue value -> Just value
            _ -> Nothing
        journal =
            [ SearchDocument (JournalKey (J.entryId e)) text
            | e <- J.findPostedEntries (bookLedger state)
            , J.isActive e
            , Just text <- [searchText (J.description e : mapMaybe J.lineMemo (J.journalLines e))]
            ]


-- | テキストの部分をつないで、shittaka が受け取れる形にする。空白だけなら 'Nothing'。
searchText :: [Text] -> Maybe Text
searchText parts
    | T.all isSpace joined = Nothing
    | otherwise = Just (withinBytes maxDocumentBytes joined)
    where
        joined = T.intercalate "\n" (filter (not . T.all isSpace) (map (T.map visible) parts))
        visible c
            | allowedControl c = c
            | isControl c = ' '
            | otherwise = c


-- | UTF-8 で @limit@ バイト以内になるよう、文字の境目で切る。
withinBytes :: Int -> Text -> Text
withinBytes limit t
    | utf8Length t <= limit = t
    | otherwise = T.pack (fitting limit (T.unpack t))
    where
        fitting room = \case
            c : rest | charBytes c <= room -> c : fitting (room - charBytes c) rest
            _ -> []
        charBytes c
            | c < '\x80' = 1
            | c < '\x800' = 2
            | c < '\x10000' = 3
            | otherwise = 4 :: Int


utf8Length :: Text -> Int
utf8Length = BS.length . TE.encodeUtf8


allowedControl :: Char -> Bool
allowedControl c = c == '\n' || c == '\t'


-- | 確かめたクエリ。
data ExploreQuery = ExploreQuery {
    queryText :: Text
    , queryLimit :: Int
    }
    deriving stock (Eq, Show)


-- | クエリの誤り。入力の内容は含めない。
data QueryError
    = EmptyQuery
    | QueryTooLong
    | QueryHasControlCharacter
    | LimitOutOfRange
    deriving stock (Eq, Show)


mkExploreQuery :: Text -> Int -> Either QueryError ExploreQuery
mkExploreQuery text limit
    | T.all isSpace text = Left EmptyQuery
    | utf8Length text > maxQueryBytes = Left QueryTooLong
    | T.any (\c -> isControl c && not (allowedControl c)) text = Left QueryHasControlCharacter
    | limit < 1 || limit > maxLimit = Left LimitOutOfRange
    | otherwise = Right (ExploreQuery text limit)


-- | 照合した候補：現在の帳簿にある記録と、類似の度合い（会計上の根拠ではない）。
data ExploreHit = ExploreHit {
    hitDocument :: SearchDocument
    , hitScore :: Float
    }
    deriving stock (Eq, Show)


-- | 探索検索の答え。索引はこの帳簿の射影から作り直したもの（揮発性）なので、対象は射影した記録の数で示す。
data ExploreView = ExploreView {
    exploreCovered :: Int
    , exploreHits :: [ExploreHit]
    }
    deriving stock (Eq, Show)


-- | shittaka の候補（識別子とスコアの順）を射影と照合する。射影にない識別子・重複・有限でないスコアは除く。
matchCandidates :: [SearchDocument] -> [(Text, Float)] -> ExploreView
matchCandidates documents candidates = ExploreView (Map.size known) (go Set.empty candidates)
    where
        known = Map.fromList [(documentId d, d) | d <- documents]
        go _ [] = []
        go seen ((key, score) : rest)
            | key `Set.member` seen || isNaN score || isInfinite score = go seen rest
            | Just d <- Map.lookup key known = ExploreHit d score : go (Set.insert key seen) rest
            | otherwise = go seen rest


-- | shittaka が入力を拒否した理由（入力の内容は含まない）。
data RejectReason
    = RejectedId
    | RejectedText
    | RejectedLimit
    | RejectedDuplicate
    | RejectedMalformed
    | RejectedIndex
    deriving stock (Bounded, Enum, Eq, Show)


-- | 探索検索だけが使えない理由（FR-SRH-007）。記帳・法定検索は止めない。
data ExploreUnavailable
    = -- | 実行ファイルがない・起動できない
      SearchMissing
    | -- | 接続してきた相手・版・トークンが合わない
      SearchUntrusted
    | -- | 途中で止まった・読めない応答
      SearchStopped
    | SearchRejected RejectReason
    deriving stock (Eq, Show)


maxDocumentBytes, maxQueryBytes, maxLimit :: Int
maxDocumentBytes = 64 * 1024
maxQueryBytes = 4 * 1024
maxLimit = 100
