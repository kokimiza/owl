-- | 「自分の履歴はここまで進んだ」という、端末の証言（設計書 2.7）。
module Eyrie.Format.Witness
    ( Witness (..)
    , WitnessDigest
    , witnessDigest
    , witnessMessage
    , sealWitness
    , openWitness
    )
where

import Control.Monad (guard, unless, when)
import Control.Monad.Trans.Class (lift)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Eyrie.Commit (CommitId, DigestName (..), Principal (..))
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Document.Canonical
import Eyrie.Failure
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.Format.Signature
import Eyrie.Name


data Witness = Witness {
    witnessRecord :: RecordName
    , witnessAuthor :: (Reference, Int)
    , witnessNumber :: Int
    -- ^ 著者ごとに増える
    , witnessPrevious :: Maybe WitnessDigest
    , witnessHeads :: Map CommitId Name
    -- ^ 除外されたコミットも含む、履歴の先端
    , witnessCount :: Int
    }
    deriving stock (Eq, Show)


-- | コミットのダイジェストとは、型も用途も違う。
newtype WitnessDigest = WitnessDigest ByteString
    deriving stock (Eq, Show)


witnessMethod :: Text
witnessMethod = "sha256/witness/1"


witnessDigest :: Witness -> WitnessDigest
witnessDigest = WitnessDigest . hashFor "eyrie/witness/1" . pure . renderPlain . witnessDocument


witnessMessage :: Text -> Witness -> SignedMessage
witnessMessage scheme witness = messageFor "eyrie/witness-signature/1" scheme (DigestName witnessMethod) digest
    where
        WitnessDigest digest = witnessDigest witness


witnessDocument :: Witness -> Plain
witnessDocument witness =
    object
        [ ("author", signatory (witnessAuthor witness))
        , ("count", count (witnessCount witness))
        , ("digest", Written witnessMethod)
        , ("heads", List (reference <$> Map.toAscList (witnessHeads witness)))
        , ("number", count (witnessNumber witness))
        , ("previous", maybe Null (\(WitnessDigest hash) -> Written (toHex hash)) (witnessPrevious witness))
        , ("record", Written (toHex (recordNameBytes (witnessRecord witness))))
        ]
    where
        count = Small . Int53 . fromIntegral


readWitness :: Methods -> Plain -> Either Unreadable Witness
readWitness methods = record do
    method <- field "digest" aText
    when (method /= witnessMethod) (lift (Left (Newer (DigestMethod (DigestName method)))))
    Witness
        <$> field "record" (bytesOf recordName)
        <*> field "author" (aSignatory methods)
        <*> field "number" aCount
        <*> field "previous" (orNull (bytesOf digest))
        <*> field "heads" heads
        <*> field "count" aCount
    where
        digest bytes = WitnessDigest bytes <$ guard (BS.length bytes == 32)
        heads value = do
            commits <- ascending methods value
            if Map.null commits then misshapen else Right commits


sealWitness
    :: Methods -> RootSecret -> RecordKey -> Nonce -> Witness -> Signature -> Either Unwritable ByteString
sealWitness methods secret key nonce witness signature = do
    let
        body = renderPlain (witnessDocument witness)
        content = contentOf body (renderPlain (object [("signature", signatureDocument signature)]))
    unless
        ((readPlain body >>= readWitness methods) == Right witness)
        (Left (WouldNotRead (Broken Misshapen)))
    maybe
        (Left CipherRefused)
        Right
        (sealEnvelope ForWitness key (witnessRecord witness) (nameFor secret witness) nonce content)


nameFor :: RootSecret -> Witness -> Name
nameFor secret witness = witnessName secret (Principal commit event)
    where
        ((commit, _), event) = witnessAuthor witness


-- | 署名は、まだ確かめていない。著者の鍵は、履歴から引く。
openWitness
    :: Methods
    -> RootSecret
    -> RecordKey
    -> RecordName
    -> ByteString
    -> Either Unreadable (Witness, Signature)
openWitness methods secret key inRecord envelope = do
    (name, content) <- openEnvelope ForWitness key inRecord envelope
    (body, closing) <- readContent content
    witness <- readPlain body >>= readWitness methods
    unless
        (nameFor secret witness == name && witnessRecord witness == inRecord)
        (Left (Broken NameDiffers))
    (witness,) <$> (readPlain closing >>= record (field "signature" aSignature))
