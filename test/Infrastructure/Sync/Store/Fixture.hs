-- | Store のテストに共通の材料。
module Infrastructure.Sync.Store.Fixture
    ( Saved
    , recordedTxs
    , recorded
    , append
    , saveAll
    , loaded
    , forkFact
    , forkAccount
    , placeBranch
    , divergedFacts
    , smallHistory
    , largeHistory
    , canonicalOf
    )
where

import Control.Monad (void)
import Data.Foldable (for_, toList)
import Data.Text (Text)
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book hiding (createBook)
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest (Manifest (..), saveManifest)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Pack (largeObject)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook, storedTips)
import Support.AppFixtures (createRequest, purchaseContent)
import Support.Fixtures (lastOf)
import Support.History (History (..), closingHistory, commit, historyEnv, recording)
import Support.Store (otherPeer, registerTestKeys, sealTx, testKeys, testPeer)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


append :: FilePath -> [Id 'KTx] -> Saved -> IO ()
append root tips (h, es) = do
    case txLink h of
        Genesis -> registerTestKeys (txBook h)
        _ -> pure ()
    Tx.appendTx testKeys root testPeer tips h es >>= either (fail . show) (const (pure ()))


saveAll :: FilePath -> [Saved] -> IO ()
saveAll root txs =
    for_ (zip ([] : map (pure . txId . fst) txs) txs) (uncurry (append root))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


forkFact :: Word64 -> Text -> BookState -> IO (Committed RecordFactResponse)
forkFact seed description s =
    either
        (fail . show)
        pure
        ( recordFact
            (historyEnv seed)
            s
            (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")
        )


forkAccount :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
forkAccount seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


-- | 他の端末が作った Tx を保存オブジェクトとして直接置き、Manifest の末端に加える。
placeBranch :: FilePath -> Saved -> IO ()
placeBranch root (h, es) = do
    registerTestKeys (txBook h)
    stored <- loaded root
    let
        digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
    Id objectId <- generateId
    body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) h es)
    createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
    (digest, bytes) <- sealTx testKeys otherPeer objectId (txBook h) body
    LBS.writeFile (objectPath root objectId) bytes
    case storedManifest stored of
        Just (m, _) -> do
            Id o <- generateId
            void $
                saveManifest
                    testKeys
                    root
                    (txBook h)
                    o
                    m {
                        manifestTips = Map.insert (txId h) digest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
        Nothing -> fail "no manifest"


divergedFacts :: FilePath -> IO (Id 'KTx, Id 'KTx)
divergedFacts root = do
    h <- closingHistory
    let
        txs = recordedTxs h
    saveAll root txs
    a <- forkFact 400 "端末Aの記録" (historyState h)
    tip <- lastOf "the saved Txs" txs
    append root [txId (fst tip)] (recorded a)
    b <- forkFact 401 "端末Bの記録" (historyState h)
    placeBranch root (recorded b)
    pure (txId (committedTx a), txId (committedTx b))


-- | P-18・P-19 用の小さい履歴：帳簿の作成と事実 4 件（親子が一列につながる）。
smallHistory :: IO History
smallHistory = factsHistory ["事実" <> T.pack (show n) | n <- [1 :: Int .. 4]]


-- | 最後の 1 件だけが 'largeObject' より大きい履歴。
largeHistory :: IO History
largeHistory = factsHistory ["事実", T.replicate (fromIntegral largeObject) "a"]


factsHistory :: [Text] -> IO History
factsHistory descriptions = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ descriptions \description ->
        commit r "record fact" \e s ->
            recordFact
                e
                s
                ( RecordFactRequest
                    Nothing
                    purchaseContent {fcDescription = description}
                    AsConfirmed
                    "手入力"
                )


-- | 正本の同一性：Tx の集合と digest・末端・再生した状態（オブジェクト ID は含めない）。
canonicalOf :: StoredBook -> (Map.Map (Id 'KTx) TxDigest, [Id 'KTx], BookState)
canonicalOf stored =
    ( Map.map stxDigest (storedTxs stored)
    , storedTips stored
    , storedState stored
    )
