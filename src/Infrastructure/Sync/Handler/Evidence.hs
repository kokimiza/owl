-- | 原本の要求への応答（設計書 9.11.8）。
module Infrastructure.Sync.Handler.Evidence
    ( serveEvidence
    )
where

import Data.Word (Word64)

import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Domain.Book (bookMembership)
import Domain.Membership (Permission (..), hasPermissionAt, membershipEpoch)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine (EvidencePiece (..))
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Originals (defaultDisk, readLocalOriginal)
import Infrastructure.Sync.Handler.Piece


serveEvidence
    :: KeyStore
    -> FilePath
    -> UUID.UUID
    -> Actor
    -> UUID.UUID
    -> UUID.UUID
    -> Word64
    -> IO (Either Word64 EvidencePiece)
serveEvidence keys root peer actor requester evidence offset = do
    opened <- openBook keys peer actor root
    case opened of
        Left _ -> pure (Left 1)
        Right b
            | not
                ( hasPermissionAt
                    (Id requester)
                    RetrieveEvidence
                    (membershipEpoch (bookMembership (openedState b)))
                    (bookMembership (openedState b))
                ) ->
                pure (Left 2)
            | otherwise -> do
                bytes <- readLocalOriginal b (defaultDisk b) (Id evidence)
                case bytes of
                    Nothing -> pure (Left 3)
                    Just whole
                        | offset > fromIntegral (BS.length whole) -> pure (Left 4)
                        | otherwise -> do
                            let
                                chunk =
                                    BS.take evidenceChunkSize (BS.drop (fromIntegral offset) whole)
                            sealed <- sealEvidencePiece keys b evidence offset (fromIntegral (BS.length whole)) chunk
                            pure case sealed of
                                Nothing -> Left 5
                                Just (wrapped, nonce, ciphertext, hash) ->
                                    Right
                                        EvidencePiece {
                                            piecePeer = peer
                                            , pieceEvidence = evidence
                                            , pieceOffset = offset
                                            , pieceTotal = fromIntegral (BS.length whole)
                                            , pieceWrappedKey = wrapped
                                            , pieceNonce = nonce
                                            , pieceCiphertext = ciphertext
                                            , pieceHash = hash
                                            }
