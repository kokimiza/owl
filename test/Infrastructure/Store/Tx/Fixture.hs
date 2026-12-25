-- | Tx のテストに共通の材料。
module Infrastructure.Store.Tx.Fixture
    ( Saved
    , appendTx
    , recordedTxs
    , recorded
    , saveAll
    , saveAll'
    , loaded
    , fork
    , returnsSatisfying
    , tipOf
    , objectOf
    , placeRaw
    , digestsIn
    , replaceOnce
    , bodyParentsOf
    , bodyHeaderOf
    , manifestOf
    , bookOf
    , problemsOf
    )
where

import Data.Foldable (for_, toList)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Port.Chart.AddAccount
import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..), encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx hiding (appendTx)
import Support.History
import Support.Store (registerRenewedKeys, registerTestKeys, sealTx, testKeys, testPeer)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


appendTx
    :: FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError (Word64, TxDigest))
appendTx root peer tips header events = do
    whenGenesis (txLink header)
    Tx.appendTx testKeys root peer tips header events
    where
        whenGenesis Genesis = registerTestKeys (txBook header)
        whenGenesis _ = pure ()


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


-- | 記録した順に、直前の末端を期待して保存する（コマンドの記録と同じ手順）。
saveAll :: FilePath -> [Saved] -> IO ()
saveAll root = saveAll' root []


-- | 末端 @expected@ の帳簿に続けて保存する。
saveAll' :: FilePath -> [Id 'KTx] -> [Saved] -> IO ()
saveAll' root expected txs =
    for_ (zip (expected : map (pure . txId . fst) txs) txs) \(tips, (h, es)) -> do
        registerRenewedKeys (txBook h) es
        appendTx root testPeer tips h es >>= either (fail . show) (const (pure ()))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


fork :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
fork seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)


tipOf :: [Saved] -> [Id 'KTx]
tipOf = foldl' (\_ (h, _) -> [txId h]) []


-- | 正本の Tx の保存オブジェクトのファイル（Tx ID から）。
objectOf :: FilePath -> Id 'KTx -> IO FilePath
objectOf root t = do
    stored <- loaded root
    maybe
        (fail ("not stored: " <> show t))
        (pure . objectPath root . stxObject)
        (Map.lookup t (storedTxs stored))


-- | 保存の手順を経ずに、端末 @peer@ が作った Tx を保存オブジェクトとして直接置く（他の端末の Tx・差し替え・複製の模擬）。
placeRaw :: FilePath -> UUID -> (Id 'KTx -> Maybe TxDigest) -> Saved -> IO TxDigest
placeRaw root peer digestOf (h, es) = do
    registerTestKeys (txBook h)
    Id objectId <- generateId
    case encodeTxBody digestOf peer (Epoch 1) h es of
        Left missing -> fail ("no digest for " <> show missing)
        Right body -> do
            createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
            (digest, bytes) <- sealTx testKeys peer objectId (txBook h) body
            LBS.writeFile (objectPath root objectId) bytes
            pure digest


-- | 保存済みの Tx の 'TxDigest' を引く（読込の結果から）。
digestsIn :: FilePath -> IO (Id 'KTx -> Maybe TxDigest)
digestsIn root = do
    stored <- loaded root
    pure \t -> stxDigest <$> Map.lookup t (storedTxs stored)


-- | 最初の一つを置き換える。
replaceOnce :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceOnce old new bytes = case BS.breakSubstring old bytes of
    (front, rest)
        | BS.null rest -> bytes
        | otherwise -> front <> new <> BS.drop (BS.length old) rest


bodyParentsOf :: StoredTx -> Map.Map (Id 'KTx) TxDigest
bodyParentsOf = bodyParents . stxBody


bodyHeaderOf :: StoredTx -> TxHeader
bodyHeaderOf = bodyHeader . stxBody


manifestOf :: FilePath -> BookId -> IO Manifest
manifestOf root book =
    loadManifest testKeys root book testPeer testPeer >>= \case
        Right (Just (m, _)) -> pure m
        other -> fail ("no manifest: " <> show other)


bookOf :: [Saved] -> IO BookId
bookOf = \case
    (h, _) : _ -> pure (txBook h)
    [] -> fail "empty history"


problemsOf :: StoredBook -> [IntegrityProblem]
problemsOf = reportProblems . storedReport
