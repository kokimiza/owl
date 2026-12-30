-- | 証憑の原本の断片の封緘と開封（設計書 9.11.8）。
module Infrastructure.Sync.Handler.Piece
    ( evidenceChunkSize
    , sealEvidencePiece
    , openEvidencePiece
    , aad
    , evidenceKey
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Word (Word64)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Hash qualified as Hash

import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.Engine (EvidencePiece (..))
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Store.BookKey (currentEvidenceKey)

import Infrastructure.Crypto qualified as Crypto


evidenceChunkSize :: Int
evidenceChunkSize = 64 * 1024


-- | 転送鍵を作り EEK で包装し、区切りを暗号化する。ChunkHash は暗号文の SHA-256。
sealEvidencePiece
    :: KeyStore
    -> OpenBook
    -> UUID.UUID
    -> Word64
    -> Word64
    -> ByteString
    -> IO (Maybe (ByteString, ByteString, ByteString, ByteString))
sealEvidencePiece keys b evidence offset total chunk = do
    eek <- evidenceKey keys b
    case eek of
        Nothing -> pure Nothing
        Just key -> do
            transferKey <- getRandomBytes 32 :: IO ScrubbedBytes
            wrapped <- Crypto.sealBytes key (aad evidence offset total) transferKey
            sealed <- Crypto.seal transferKey (aad evidence offset total) chunk
            pure case (wrapped, sealed) of
                (Right (wrapNonce, wrappedKey), Right (nonce, ciphertext)) ->
                    Just
                        ( wrapNonce <> wrappedKey
                        , nonce
                        , ciphertext
                        , BA.convert (Hash.hashWith Hash.SHA256 ciphertext)
                        )
                _ -> Nothing


openEvidencePiece
    :: KeyStore -> OpenBook -> EvidencePiece -> IO (Maybe ByteString)
openEvidencePiece keys b piece
    | BA.convert (Hash.hashWith Hash.SHA256 (pieceCiphertext piece)) /= pieceHash piece =
        pure Nothing
    | otherwise = do
        eek <- evidenceKey keys b
        pure case eek of
            Nothing -> Nothing
            Just key -> do
                let
                    (wrapNonce, wrappedKey) = BS.splitAt 24 (pieceWrappedKey piece)
                    aad' = aad (pieceEvidence piece) (pieceOffset piece) (pieceTotal piece)
                transferKey <- either (const Nothing) Just (Crypto.openBytes key wrapNonce aad' wrappedKey)
                either
                    (const Nothing)
                    Just
                    (Crypto.open transferKey (pieceNonce piece) aad' (pieceCiphertext piece))


aad :: UUID.UUID -> Word64 -> Word64 -> ByteString
aad evidence offset total =
    TE.encodeUtf8
        ( "owl/evidence-transfer/1"
            <> UUID.toText evidence
            <> ":"
            <> T.pack (show offset <> ":" <> show total)
        )


evidenceKey :: KeyStore -> OpenBook -> IO (Maybe ScrubbedBytes)
evidenceKey keys b | Just _ <- openedChronicle b = fmap snd <$> currentEvidenceKey (b {openedKeys = keys})
evidenceKey keys b = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repository) -> go 1 Nothing
        where
            go version latest
                | version > 10000 = pure latest
                | otherwise =
                    readKey keys repository (openedPeer b) (EvidenceKey version) >>= \case
                        Right (Just key) -> go (version + 1) (Just key)
                        _ -> pure latest
