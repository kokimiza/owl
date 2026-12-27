-- | 宣言された値を、すべての端末が宣言を受け取ってから保存オブジェクトから消す（9.15.3、9.15.4）。
module Infrastructure.Store.Tx.Erase
    ( heldErasures
    , readyErasures
    , PendingRedaction (..)
    , pendingRedactionsOf
    , eraseDeclared
    , eraseDeclaredLocked
    , eraseReadyLocked
    )
where

import Control.Monad (filterM, when)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, removePathForcibly)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (bookMembership, isDiverged)
import Domain.Book.Erasure
import Domain.Membership (Member (..), PeerId, findAllMembers)
import Domain.Redaction (RedactedValue (..))
import Domain.Shared.Id (Id (..), Kind (KEvidence, KTx))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest (Manifest (..), loadManifest)
import Infrastructure.Store.Object (objectPath, withoutValues)
import Infrastructure.Store.Pack (rewritePacks)
import Infrastructure.Store.Tx.Load
import Infrastructure.Store.Tx.Stored


-- | 宣言した抹消と、その実体をまだ消せない理由（なければ消してよい）。既に消した値だけの宣言も含む。
heldErasures :: KeyStore -> FilePath -> UUID -> StoredBook -> IO [(DeclaredErasure, [ErasureHold])]
heldErasures keys root peer stored = case declaredErasures history of
    [] -> pure []
    declared -> do
        witnessed <- witnessedTips keys root peer stored
        pure [(e, erasureHolds (Id peer) witnessed history branched (storedState stored) e) | e <- declared]
    where
        history = storedHistory stored
        branched = any isDiverged (storedLineage stored)


-- | 有効な端末が署名した最新の目録の末端。読めない目録は、ないものとする（受け取ったと確かめられない）。
witnessedTips :: KeyStore -> FilePath -> UUID -> StoredBook -> IO (Map PeerId (Set (Id 'KTx)))
witnessedTips keys root peer stored = case storedBookId stored of
    Nothing -> pure Map.empty
    Just book ->
        Map.fromList . concat
            <$> traverse (tipsOf book) (findAllMembers (bookMembership (storedState stored)))
    where
        tipsOf book member
            | isNothing (memberRevokedAt member)
            , Id other <- memberPeer member =
                loadManifest keys root book peer other >>= \case
                    Right (Just (manifest, _)) -> pure [(memberPeer member, Map.keysSet (manifestTips manifest))]
                    _ -> pure []
            | otherwise = pure []


-- | 宣言したが、実体をまだ消していないもの。
data PendingRedaction
    = -- | 値（Tx と番号）
      WaitingValues (NonEmpty (Id 'KTx, Int))
    | WaitingOriginal (Id 'KEvidence)
    deriving stock (Eq, Show)


{- | 宣言した抹消のうち、この端末のファイルに残っている値と、消せない理由のある原本。理由とともに返す。
原本は保存先を読まないので、消してよくなったものは含まない。
-}
pendingRedactionsOf
    :: KeyStore -> FilePath -> UUID -> StoredBook -> IO [(PendingRedaction, [ErasureHold])]
pendingRedactionsOf keys root peer stored = do
    declared <- heldErasures keys root peer stored
    pure
        [ (waiting, holds)
        | (e, holds) <- declared
        , Just waiting <- [remaining holds (erasureTarget e)]
        ]
    where
        inFiles = Set.fromList [(stxId tx, n) | (tx, slots) <- pendingErasures stored, n <- Set.toList slots]
        remaining holds = \case
            ErasesValues values ->
                WaitingValues
                    <$> nonEmpty
                        [ slot
                        | v <- toList values
                        , let
                            slot = (redactedTx v, redactedSlot v)
                        , slot `Set.member` inFiles
                        ]
            ErasesOriginal evidence
                | null holds -> Nothing
                | otherwise -> Just (WaitingOriginal evidence)


-- | この端末のファイルから、いま消してよい値。控えは宣言だけで、帳簿の記載事項は待つ理由がなくなってから消す。
readyErasures :: KeyStore -> FilePath -> UUID -> StoredBook -> IO [(StoredTx, Set Int)]
readyErasures keys root peer stored = case pendingErasures stored of
    [] -> pure []
    pending -> do
        declared <- heldErasures keys root peer stored
        let
            slotsWhere p =
                Map.fromListWith
                    (<>)
                    [ (redactedTx value, Set.singleton (redactedSlot value))
                    | (DeclaredErasure {erasureTarget = ErasesValues values}, holds) <- declared
                    , p holds
                    , value <- toList values
                    ]
            allowed = slotsWhere null
            -- 同じ値を二度宣言することがあるので、一つでも消してよければ消す
            held =
                Map.differenceWith
                    (\waiting done -> Just (waiting `Set.difference` done))
                    (slotsWhere (not . null))
                    allowed
        pure
            [ (tx, slots)
            | (tx, concealed) <- pending
            , let
                slots = concealed `Set.difference` Map.findWithDefault Set.empty (stxId tx) held
            , not (Set.null slots)
            ]


{- | 抹消を宣言した値のうち、消してよいものを、この端末のファイルから消す（9.15.3）。消した Tx の数を返す。

同じオブジェクトがばらのファイルと Pack の両方にあれば、両方から消す。
ファイルごとに原子的に置き換え、途中で止まっても宣言は残っているので、次に開いたときに残りを消す。
値を写した派生データ（検索用 Index など）も消す。
-}
eraseDeclared :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclared keys root peer = guarded (withLock root peer (eraseDeclaredLocked keys root peer))


-- | 'eraseDeclared' のロックの中の処理。
eraseDeclaredLocked :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclaredLocked keys root peer =
    loadBook keys root peer >>= either (pure . Left) (fmap Right . eraseReadyLocked keys root peer)


-- | 読み込んだ帳簿について、消してよい値を消す（ロックの中で使う）。消した Tx の数を返す。
eraseReadyLocked :: KeyStore -> FilePath -> UUID -> StoredBook -> IO Int
eraseReadyLocked keys root peer stored = do
    ready <- readyErasures keys root peer stored
    case (storedBookId stored, ready) of
        (Just book, _ : _) -> do
            let
                targets = Map.fromList [(stxObject tx, slots) | (tx, slots) <- ready]
                erase objectId bytes =
                    withoutValues keys peer book (Map.findWithDefault Set.empty objectId targets) bytes
                        >>= either fail pure
            loose <- filterM (doesFileExist . objectPath root) (Map.keys targets)
            -- 先に Pack から消す。読込はばらのファイルを優先するので、逆の順で止まると、Pack に残った値を見つけられない。
            -- ばらのファイルがあるオブジェクトは Pack から除く（ばらの方を次に消す）
            rewritePacks root (Map.keys targets) \objectId bytes ->
                if objectId `elem` loose then pure Nothing else Just . LBS.toStrict <$> erase objectId bytes
            for_ loose \objectId -> do
                let
                    file = objectPath root objectId
                readStrict file >>= erase objectId >>= writeDurably root True file
            exists <- doesDirectoryExist (cacheDir root)
            when exists (removePathForcibly (cacheDir root))
            pure (length ready)
        _ -> pure 0
