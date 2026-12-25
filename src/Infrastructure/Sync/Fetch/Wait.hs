-- | エンジンの出来事と時間切れの待ち合わせ（設計書 9.11.8）。
module Infrastructure.Sync.Fetch.Wait
    ( waitCandidate
    , waitPiece
    , noteEvent
    , nextEvent
    , engineFailure
    , authWaitMs
    , chunkWaitMs
    , pollMs
    )
where

import Control.Concurrent.Chan (Chan, readChan)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Timeout (timeout)

import Data.Set qualified as Set

import Domain.Shared.Id (Id (..), Kind (KPeer))
import Infrastructure.Engine (Engine, EvidencePiece (..), givenUp)
import Infrastructure.Sync.Fetch.Type


-- | 候補のうち認証済みのものが現れるまで待つ。既に認証済みならすぐ返す。
waitCandidate
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> [Id 'KPeer]
    -> Int
    -> IO (Either FetchError (Maybe (Id 'KPeer)))
waitCandidate engine events authenticated candidates budget = do
    known <- readIORef authenticated
    case filter (\(Id candidate) -> candidate `Set.member` known) candidates of
        candidate : _ -> pure (Right (Just candidate))
        []
            | budget <= 0 -> pure (Right Nothing)
            | otherwise ->
                nextEvent engine events pollMs >>= \case
                    Left err -> pure (Left err)
                    Right Nothing -> waitCandidate engine events authenticated candidates (budget - pollMs)
                    Right (Just event) -> do
                        noteEvent authenticated event
                        waitCandidate engine events authenticated candidates (budget - pollMs)


waitPiece
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> UUID
    -> UUID
    -> Int
    -> IO (Either FetchError (Either Word64 EvidencePiece))
waitPiece engine events authenticated from evidence budget
    | budget <= 0 = pure (Left FetchTimedOut)
    | otherwise =
        nextEvent engine events pollMs >>= \case
            Left err -> pure (Left err)
            Right Nothing -> waitPiece engine events authenticated from evidence (budget - pollMs)
            Right (Just event) -> do
                noteEvent authenticated event
                case event of
                    PieceArrived piece
                        | piecePeer piece == from && pieceEvidence piece == evidence ->
                            pure (Right (Right piece))
                    PieceRefused refusedFrom refusedEvidence reason
                        | refusedFrom == from && refusedEvidence == evidence ->
                            pure (Right (Left reason))
                    _ -> waitPiece engine events authenticated from evidence (budget - pollMs)


noteEvent :: IORef (Set UUID) -> FetchEvent -> IO ()
noteEvent authenticated = \case
    AuthenticatedPeer peer ->
        atomicModifyIORef' authenticated (\known -> (Set.insert peer known, ()))
    _ -> pure ()


-- | 次の出来事を少しだけ待つ。hushway が諦めていれば、その理由を返す。
nextEvent :: Engine -> Chan FetchEvent -> Int -> IO (Either FetchError (Maybe FetchEvent))
nextEvent engine events waitMs = do
    stopped <- givenUp engine
    case stopped of
        Just stop -> pure (Left (FetchEngineUnavailable stop))
        Nothing -> Right <$> timeout (waitMs * 1000) (readChan events)


engineFailure :: Engine -> IO (Either FetchError a)
engineFailure engine =
    givenUp engine >>= \case
        Just stop -> pure (Left (FetchEngineUnavailable stop))
        Nothing -> pure (Left FetchTimedOut)


-- | 認証を待つ長さと、区切り一つを待つ長さ（ミリ秒）。
authWaitMs, chunkWaitMs, pollMs :: Int
authWaitMs = 30000
chunkWaitMs = 30000
pollMs = 200
