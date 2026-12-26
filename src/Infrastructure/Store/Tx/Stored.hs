{-# LANGUAGE MultiWayIf #-}

-- | 検証を終えて読み込んだ帳簿と Tx。
module Infrastructure.Store.Tx.Stored
    ( StoredTx (..)
    , StoredBook (..)
    , storedObjectFiles
    , storedManifestBytes
    , LoadReport (..)
    , storedTips
    , storedHistory
    , unreadableHistory
    , pendingErasures
    , tipDigests
    , challengeValue
    , ancestors
    , descendants
    )
where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Book.RedactionScope (declaredValues)
import Domain.Book.TxHistory (HistoryError (..))
import Domain.Event (DomainEvent (..))
import Domain.Shared.Digest (ManifestHash, TxDigest)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Store.KeyEnvelope (KeyEnvelope)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Tx.Observation


{- | 読み込んだ Tx：body・'TxDigest'・保存オブジェクトの ID。

欄は計算し終えて持つ。先送りにすると、普通の Tx では空の 'stxChallenge' まで、それを求めるための body を全件つかみ続ける（12.4）。
-}
data StoredTx = StoredTx {
    stxBody :: !TxBody
    , stxDigest :: !TxDigest
    , stxObject :: !UUID
    , stxSlots :: !Int
    -- ^ 抹消できる値の数（消えているものを含む。9.15.3）
    , stxErased :: !(Set Int)
    -- ^ 消えている値の番号
    , stxChallenge :: !(Maybe Value)
    -- ^ 署名した body（承認・所有の証明がある Tx だけ。証拠のダイジェストの対象、6.25.2）
    }
    deriving stock (Eq, Show)


-- | 読み込んだ正本。
data StoredBook = StoredBook {
    -- @owl.toml@ の帳簿 ID（まだ作られていなければ 'Nothing'）
    storedBookId :: Maybe BookId
    , storedTxs :: Map (Id 'KTx) StoredTx
    -- ^ 正本に含める Tx（Manifest の末端から到達できるものと、その子孫で Manifest の更新の前に中断したもの）
    , storedLineage :: Maybe Lineage
    , storedState :: BookState
    , storedManifest :: Maybe (Manifest, ManifestHash)
    , storedSeen :: Map UUID Word64
    , storedReport :: LoadReport
    , storedKeyEnvelopes :: [KeyEnvelope]
    -- ^ 鍵配布の記録（9.8.3）。署名の検証は使うときに行う
    , storedSnapshot :: StoreSnapshot
    -- ^ 読み込む前の正本のファイルの様子。追記のときに変わっていなければ読み直さない（'appendKnown'）
    }
    deriving stock (Eq, Show)


-- | 読み込んだ正本を構成したファイル（読込が読んだ、ばらのオブジェクトと Pack）。
storedObjectFiles :: StoredBook -> [FilePath]
storedObjectFiles b = case storedSnapshot b of
    StoreSnapshot files _ _ _ -> Set.toAscList files
    Unobserved -> []


-- | 読み込んだ正本が使った自端末の Manifest のバイト列（読込の後にファイルを読み直さないため）。
storedManifestBytes :: StoredBook -> Maybe ByteString
storedManifestBytes b = case storedSnapshot b of
    StoreSnapshot _ manifest _ _ -> manifest
    Unobserved -> Nothing


-- | 目録の照合（9.4.2）と巻き戻しの検出（9.4.3）の結果、中断の残骸（9.5.3）。
data LoadReport = LoadReport {
    -- Error：照会はできるが更新を拒否する
    reportProblems :: [IntegrityProblem]
    , reportPending :: [Id 'KTx]
    -- ^ Info：Manifest の更新の前に中断した Tx。次の書込で Manifest に含める
    , reportUnreachable :: [Id 'KTx]
    -- ^ Warning：Manifest の末端から到達できず、その子孫でもない Tx。正本に含めない
    , reportRollback :: Maybe RollbackSign
    -- ^ Warning：自端末の Manifest が、この端末が最後に書いたものと食い違う
    , reportLeftovers :: [FilePath]
    -- ^ 中断した書込の一時ファイル。Tx としては存在しない
    , reportSeenLost :: Bool
    -- ^ Warning：受け入れた Manifest の番号の記録か、資格情報ストアの控えを読めない（またはどちらもない）ので、巻き戻しを検出できない
    , reportCacheDiffers :: Bool
    -- ^ Warning：全件を再生したとき（@owl check@）、状態キャッシュから続けた再生の結果が全件の再生と違った（9.13.1）
    }
    deriving stock (Eq, Show)


storedTips :: StoredBook -> [Id 'KTx]
storedTips = maybe [] (sort . toList . lineageTips) . storedLineage


unreadableHistory :: HistoryError -> StoreError
unreadableHistory = \case
    BrokenLineage errors -> StoreLineage errors
    ReplayFailed e -> StoreReplay e


-- | 正本の Tx（ヘッダとイベント）。統合の判断（'Domain.Book.Merge'）に渡す。
storedHistory :: StoredBook -> [(TxHeader, [DomainEvent])]
storedHistory b = [(bodyHeader (stxBody t), bodyEvents (stxBody t)) | t <- Map.elems (storedTxs b)]


-- | 抹消を宣言したのに、この端末のファイルにまだ残っている値。
pendingErasures :: StoredBook -> [(StoredTx, Set Int)]
pendingErasures b =
    [ (stored, rest)
    | (t, slots) <- Map.toList (declaredValues (bodyEvents . stxBody <$> storedTxs b))
    , Just stored <- [Map.lookup t (storedTxs b)]
    , let
        rest = Set.filter (\n -> n >= 0 && n < stxSlots stored) slots `Set.difference` stxErased stored
    , not (Set.null rest)
    ]


-- | @txs@ のうち、ほかの @txs@ の親でないものの TxDigest（状態キャッシュが覆う Tx の内容に対応する値）。
tipDigests :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set TxDigest
tipDigests table txs =
    Set.fromList
        [ stxDigest stored
        | t <- Set.toList (txs `Set.difference` parents)
        , Just stored <- [Map.lookup t table]
        ]
    where
        parents =
            Set.fromList
                [ p
                | t <- Set.toList txs
                , Just stored <- [Map.lookup t table]
                , p <- Map.keys (bodyParents (stxBody stored))
                ]


-- | 証拠のダイジェストの対象。証拠のない Tx では使わない値で、証拠と一致することはない。
challengeValue :: StoredTx -> Value
challengeValue = fromMaybe Aeson.Null . stxChallenge


-- | 末端から親をたどって到達できる Tx（表にない親はたどらない）。
ancestors :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx)
ancestors table = go Set.empty . toList
    where
        go seen = \case
            [] -> seen
            t : rest
                | t `Set.member` seen -> go seen rest
                | Just stored <- Map.lookup t table ->
                    go (Set.insert t seen) (Map.keys (bodyParents (stxBody stored)) <> rest)
                | otherwise -> go seen rest


{- | Manifest の末端の子孫で、まだ Manifest に含まれていない Tx（9.4.2 の Info）。
親がすべて末端か、既に子孫と分かった Tx であるものを、末端から子の向きにたどる。
Manifest がなければ（最初の書込の前に中断した、別の端末から複製した帳簿）、最初の Tx から始める。
-}
descendants :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx) -> Bool -> Set (Id 'KTx)
descendants table tips covered noManifest = go Set.empty (concatMap childrenOf (toList tips) <> roots)
    where
        children =
            Map.fromListWith
                (<>)
                [(p, [t]) | (t, s) <- Map.toList table, p <- Map.keys (bodyParents (stxBody s))]
        childrenOf t = Map.findWithDefault [] t children
        roots = [t | noManifest, (t, s) <- Map.toList table, Map.null (bodyParents (stxBody s))]
        go found = \case
            [] -> found
            t : rest
                | t `Set.member` found || t `Set.member` covered -> go found rest
                | Just s <- Map.lookup t table
                , all (\p -> p `Set.member` tips || p `Set.member` found) (Map.keys (bodyParents (stxBody s))) ->
                    go (Set.insert t found) (childrenOf t <> rest)
                | otherwise -> go found rest
