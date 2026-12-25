-- | 候補の端末からの受け取り（設計書 9.11.8）。
module Infrastructure.Sync.Fetch.Transfer
    ( tryCandidates
    , fetchChunks
    )
where

import Control.Concurrent.Chan (Chan)
import Data.IORef (IORef)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.UUID.Types (UUID)

import Domain.Shared.Id (Id (..), Kind (KPeer))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine (Engine, EvidencePiece (..), fetchEvidence)
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Sync.Fetch.Assembly
import Infrastructure.Sync.Fetch.Type
import Infrastructure.Sync.Fetch.Wait
import Infrastructure.Sync.Handler (openEvidencePiece)

import Domain.Evidence qualified as E


-- | 認証できた候補から順に試す。原本がない相手では、続きの位置から次の候補に求める。
tryCandidates
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> KeyStore
    -> OpenBook
    -> E.EvidenceId
    -> [Id 'KPeer]
    -> EvidenceAssembly
    -> Maybe FetchError
    -> IO (Either FetchError (UUID, EvidenceAssembly))
tryCandidates engine events authenticated keys session evidenceId candidates assembly lastError =
    waitCandidate engine events authenticated candidates authWaitMs >>= \case
        Left err -> pure (Left (fromMaybe err lastError))
        Right Nothing -> pure (Left (fromMaybe FetchTimedOut lastError))
        Right (Just candidate@(Id from)) ->
            fetchChunks engine events authenticated keys session evidenceId from assembly >>= \case
                Right done -> pure (Right (from, done))
                Left err@(FetchRefused _ reason)
                    | reason == 2 -> pure (Left err)
                    | otherwise ->
                        tryCandidates
                            engine
                            events
                            authenticated
                            keys
                            session
                            evidenceId
                            (filter (/= candidate) candidates)
                            assembly
                            (Just err)
                Left err -> pure (Left err)


fetchChunks
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> KeyStore
    -> OpenBook
    -> E.EvidenceId
    -> UUID
    -> EvidenceAssembly
    -> IO (Either FetchError EvidenceAssembly)
fetchChunks engine events authenticated keys session evidenceId@(Id evidence) from assembly
    | assemblyComplete assembly = pure (Right assembly)
    | otherwise = do
        sent <- fetchEvidence engine from evidence (assemblyNextOffset assembly)
        if not sent
            then engineFailure engine
            else
                waitPiece engine events authenticated from evidence chunkWaitMs >>= \case
                    Left err -> pure (Left err)
                    Right (Left reason) -> pure (Left (FetchRefused from reason))
                    Right (Right piece) -> do
                        plain <- openEvidencePiece keys session piece
                        case plain of
                            Nothing -> pure (Left FetchDecryptFailed)
                            Just chunk ->
                                case addEvidenceChunk
                                    assembly
                                    (pieceOffset piece)
                                    (pieceTotal piece)
                                    chunk of
                                    Nothing -> pure (Left FetchInvalidPiece)
                                    Just assembly' ->
                                        fetchChunks
                                            engine
                                            events
                                            authenticated
                                            keys
                                            session
                                            evidenceId
                                            from
                                            assembly'
