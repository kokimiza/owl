-- | Merge のテストに共通の材料。
module Domain.Book.Merge.Fixture
    ( StoredTx
    , stored
    , fork
    , base
    , recordOther
    , addLeaf
    , revising
    , retracting
    , sharedBy
    , stampOf
    , resolving
    , readAgain
    , contentsOf
    , BranchChange (..)
    , baseTxs
    , mergeAt
    , rejectedWith
    , BranchShape (..)
    , branchShape
    , branchOf
    )
where

import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Word (Word64)
import Test.QuickCheck (Gen, chooseInt, elements)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (CommandEnv (..), Committed (..), txIdOf)
import Application.Command.Error (AppError)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Merge
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Support.AppFixtures (createRequest, purchaseContent)
import Support.History

import Domain.Book.Account qualified as Account
import Domain.Fact qualified as Fact


type StoredTx = (TxHeader, [DomainEvent])


stored :: Committed r -> StoredTx
stored c = (committedTx c, toList (committedEvents c))


fork
    :: Word64
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> BookState
    -> IO (Committed r)
fork seed run state = either (fail . show) pure (run (historyEnv seed) state)


-- | 分岐の共通の祖先：帳簿の作成と確定した事実が一つ（事実の表示形式の ID とともに）。
base :: IO (History, Text)
base = do
    ref <- newIORef ""
    h <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        f <- commit r "record fact" \e s -> recordFact e s (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
        writeIORef ref (responseRecordedFact f)
    (h,) <$> readIORef ref


recordOther :: Text -> CommandEnv -> BookState -> Either AppError (Committed RecordFactResponse)
recordOther description e s =
    recordFact
        e
        s
        (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")


addLeaf :: Text -> CommandEnv -> BookState -> Either AppError (Committed AddAccountResponse)
addLeaf code e s = addAccount e s (AddAccountRequest code "分岐で追加" "51" True False False False)


revising :: Text -> CommandEnv -> BookState -> Either AppError (Committed ReviseFactResponse)
revising fact e s =
    reviseFact
        e
        s
        (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")


retracting :: Text -> CommandEnv -> BookState -> Either AppError (Committed RetractFactResponse)
retracting fact e s = retractFact e s (RetractFactRequest Nothing fact "二重登録")


-- | 一つの Tx の後から分かれた二つの系列（無関係の記録を一つずつ）。
sharedBy :: BookState -> IO [StoredTx]
sharedBy state = do
    a <- fork 301 (recordOther "A") state
    b <- fork 302 (recordOther "B") state
    pure [stored a, stored b]


stampOf :: Word64 -> ResolutionStamp
stampOf seed =
    ResolutionStamp {
        resolutionTx = txIdOf env
        , resolvedBy = envActor env
        , resolvedAt = envRecordedAt env
        }
    where
        env = historyEnv seed


-- | 残す系列を選んで解決する。
resolving :: Word64 -> TxHeader -> [StoredTx] -> IO Merged
resolving seed kept txs =
    either (fail . show) pure (resolveBranches (stampOf seed) (txId kept) "残す系列を選んだ" txs)


-- | 保存した後の読込と同じ手順（線形化して再生する）。
readAgain :: [StoredTx] -> IO BookState
readAgain txs = do
    lineage <- either (fail . show) pure (linearize (map fst txs))
    let
        events = Map.fromList [(txId header, es) | (header, es) <- txs]
    either
        (fail . show)
        pure
        ( replayHistory
            [(header, Map.findWithDefault [] (txId header) events) | header <- lineageOrder lineage]
        )


-- | Tx の並びを除いた帳簿の内容（ここのテストが変えるもの）。
contentsOf :: BookState -> (Fact.FactState, Account.ChartState)
contentsOf state = (bookFacts state, bookChart state)


-- | 系列の末端が記録すること（三つ以上の系列の統合の性質テスト）。
data BranchChange = Unrelated | Revises | Retracts | ChangesChart
    deriving stock Show


baseTxs :: History -> [StoredTx]
baseTxs = map (fmap toList) . historyTxs


mergeAt :: TxHeader -> [StoredTx] -> Either MergeError Merged
mergeAt local = mergeBranches (txId local) mempty


rejectedWith :: (MergeError -> Bool) -> Either MergeError Merged -> Bool
rejectedWith p = either p (const False)


-- | P-17 の入力：両系列の長さと、競合（帳簿全体に効く変更）を混ぜるかどうか。
data BranchShape = BranchShape {
    shapeLeft :: Int
    , shapeRight :: Int
    , shapeConflict :: Bool
    , shapeSeed :: Word64
    }
    deriving stock Show


branchShape :: Gen BranchShape
branchShape =
    BranchShape
        <$> chooseInt (1, 3)
        <*> chooseInt (1, 3)
        -- 半分は統合できる分岐、半分は競合する分岐（受理・拒否の両方を保証する）
        <*> elements [False, False, True, True]
        <*> (fromIntegral <$> chooseInt (0, 100000))


-- | 共通の祖先から、事実を @count@ 件記録した系列を作る。先頭だけ競合にできる。
branchOf :: Word64 -> Int -> Bool -> BookState -> IO (BookState, [StoredTx])
branchOf seed count conflict state = go seed count state []
    where
        go _ 0 s acc = pure (s, reverse acc)
        go n remaining s acc = do
            (next, committed) <-
                if conflict && null acc
                    then (\c -> (committedState c, stored c)) <$> fork n (addLeaf ("518" <> T.show (n `mod` 10))) s
                    else (\c -> (committedState c, stored c)) <$> fork n (recordOther ("記録" <> T.show n)) s
            go (n + 1) (remaining - 1) next (committed : acc)
