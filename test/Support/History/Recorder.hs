-- | ユースケースを順に実行し、Tx ヘッダとイベントを記録する道具。
module Support.History.Recorder
    ( Recorded
    , History (..)
    , historyEnv
    , Recorder (..)
    , recording
    , commit
    , commitWithAcks
    , inBook
    , reasonOf
    , keepId
    , line
    , mkId
    )
where

import Control.Monad (void)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Time.LocalTime (minutesToTimeZone)
import Data.Word (Word64)

import Data.UUID.Types qualified as UUID

import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Run (commitCommands)
import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Input
import Domain.Book (BookCommand, BookError (..), BookState, TxHeader, emptyBookState)
import Domain.Book.Account (Side (..))
import Domain.Closing (ClosingError (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check (checkId)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason, mkReason)
import Support.AppFixtures (dummyFounder, dummyPeer)


-- | 一つの Tx：ヘッダとイベント。
type Recorded = (TxHeader, NonEmpty DomainEvent)


-- | 記録した Tx（記録順）と、最後の状態。
data History = History {
    historyState :: BookState
    , historyTxs :: [Recorded]
    }


{- | @seed@ 番目の Tx の実行文脈。Tx の識別子と記録の識別子の末尾 8 桁は、Tx ごとに異なる。
記録日時は Tx の順に 1 秒ずつ進める。
-}
historyEnv :: Word64 -> CommandEnv
historyEnv seed =
    CommandEnv {
        envActor = declaredUser "owner"
        , envRecordedAt = UTCTime (fromGregorian 2027 3 1) (secondsToDiffTime (fromIntegral seed))
        , envBookZone = minutesToTimeZone 540
        , envIds =
            mkIdSupply \n ->
                UUID.fromWords64 (0x0197000000007000 + seed) (0x8000000000000000 + seed * 0x10000 + fromIntegral n)
        , envPeer = dummyPeer
        , envFounder = Just dummyFounder
        , envApproval = Nothing
        , envCredentialProofs = []
        , envProofAssertions = []
        , envProofDigest = sha256 ""
        , envDraft = False
        }


newtype Recorder = Recorder (IORef History)


recording :: (Recorder -> IO ()) -> IO History
recording steps = do
    ref <- newIORef (History emptyBookState [])
    steps (Recorder ref)
    readIORef ref


-- | 応答の短縮 ID を確定直後の状態で正式な ID に解決する（後の記録と衝突し得るため）。
keepId
    :: (BookState -> Text -> Either [RequestError] i)
    -> (r -> Text)
    -> Either AppError (Committed r)
    -> Either AppError (Committed i)
keepId resolve field result = do
    c <- result
    i <- either (Left . InvalidRequest) Right (resolve (committedState c) (field (committedResponse c)))
    pure (i <$ c)


-- | ユースケースを次の Tx として実行し、応答を返す。拒否されたらテスト失敗（どの手順かを示す）。
commit
    :: Show e => Recorder -> String -> (CommandEnv -> BookState -> Either e (Committed r)) -> IO r
commit (Recorder ref) label run = do
    History state txs <- readIORef ref
    case run (historyEnv (fromIntegral (length txs) + 1)) state of
        Left e -> fail (label <> ": " <> show e)
        Right c -> do
            modifyIORef' ref \_ -> History (committedState c) (txs <> [(committedTx c, committedEvents c)])
            pure (committedResponse c)


-- | 締め：承認が必要な検証を一度ドメインに尋ね、すべてに理由を付けて実行する。
commitWithAcks
    :: Recorder
    -> String
    -> ([AckRequest] -> CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO r
commitWithAcks recorder@(Recorder ref) label run = do
    History state txs <- readIORef ref
    acks <- case run [] (historyEnv (fromIntegral (length txs) + 1)) state of
        Left (Rejected [BookClosingError (Unacknowledged checks)]) ->
            pure [AckRequest (checkId c) "内容を確認済み" | c <- checks]
        _ -> pure []
    commit recorder label (run acks)


line :: Text -> Side -> Integer -> LineRequest
line account side amount = LineRequest account side amount Nothing Nothing Nothing Nothing Nothing []


-- | ドメインのコマンドを直接使って一つの Tx を記録する（ユースケースのない記録）。
inBook :: Recorder -> String -> (BookState -> Either AppError (NonEmpty BookCommand)) -> IO ()
inBook r label commands = void $ commit r label \e s -> commands s >>= commitCommands e s


reasonOf :: Text -> IO Reason
reasonOf = either (fail . show) pure . mkReason


-- | ドメインのコマンドを直接使う記録の識別子（ユースケースの識別子とは上位の語で分ける）。
mkId :: Word64 -> Id k
mkId n = Id (UUID.fromWords64 0x0198000000007000 (0x8000000000000000 + n))
