-- | 挨拶と返事を、二つの端末の間で受け渡す。
module Exchanging
    ( wide
    , collected
    , collectedWithin
    , collectedFor
    , collectedBy
    , receivingWith
    , receiving
    , exchanged
    , everything
    , sealedBy
    , commitsOf
    , attachmentsOf
    )
where

import Data.ByteString (ByteString)
import Data.IORef

import Data.Set qualified as Set

import Eyrie
import Eyrie.Format.Envelope (headerKey, readHeader)
import Eyrie.Format.Message (Greeting (..), Parcel (..), ParcelLimit (..), readGreeting, readParcel)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks


wide :: Int
wide = 16 * 1024 * 1024


collected :: Passbook -> ByteString -> IO [ByteString]
collected = collectedWithin wide


collectedWithin :: Int -> Passbook -> ByteString -> IO [ByteString]
collectedWithin = collectedFor theFounder


-- | 相手を決めて、返事を集める。
collectedFor :: (Passbook -> Principal) -> Int -> Passbook -> ByteString -> IO [ByteString]
collectedFor = collectedBy theFounder


collectedBy
    :: (Passbook -> Principal)
    -> (Passbook -> Principal)
    -> Int
    -> Passbook
    -> ByteString
    -> IO [ByteString]
collectedBy me peer limit r hello = do
    sent <- newIORef []
    respond r (me r) (peer r) (ParcelLimit limit) hello (\parcel -> modifyIORef' sent (parcel :))
        >>= outcome
    reverse <$> readIORef sent


receivingWith
    :: (Received () Permission Act Balances Problem -> IO ())
    -> Passbook
    -> (Passbook -> Principal)
    -> [ByteString]
    -> IO Passbook
receivingWith noticing r me = foldl' step' (pure r)
    where
        step' earlier parcel = do
            now <- earlier
            got <- receiveParcel now (me now) (const True) parcel >>= outcome
            noticing got
            pure (recordNow (imported got))


receiving :: Passbook -> (Passbook -> Principal) -> [ByteString] -> IO Passbook
receiving = receivingWith (const (pure ()))


-- | 双方が証言してから、一度ずつ挨拶し、返事を受け取る。
exchanged
    :: (Disk, ByteString, Passbook -> Principal)
    -> (Disk, ByteString, Passbook -> Principal)
    -> IO (Disk, Disk)
exchanged (one, signOne, whoOne) (two, signTwo, whoTwo) = do
    (helloOne, one') <- onDisk one (saluting signOne whoOne)
    (helloTwo, two') <- onDisk two (saluting signTwo whoTwo)
    fromTwo <-
        fst <$> onDisk two' (\store -> opening store >>= \r -> collectedBy whoTwo whoOne wide r helloOne)
    fromOne <-
        fst <$> onDisk one' (\store -> opening store >>= \r -> collectedBy whoOne whoTwo wide r helloTwo)
    (,)
        <$> (snd <$> onDisk one' (\store -> opening store >>= \r -> receiving r whoOne fromTwo))
        <*> (snd <$> onDisk two' (\store -> opening store >>= \r -> receiving r whoTwo fromOne))
    where
        saluting signs who store = do
            r <- opening store
            _ <- attest r (who r) (signerFor signs) [] >>= either (fail . show) pure
            greet r (who r) >>= either (fail . show) (pure . toSend)


everything :: Passbook -> IO [ByteString]
everything r = carried <$> (envelopesFor r maxBound (lackedBy r Set.empty) >>= either (fail . show) pure)


sealedBy :: ByteString -> Maybe KeyName
sealedBy hello = do
    summary' <- either (const Nothing) sealedSummary (readGreeting hello)
    either (const Nothing) (Just . headerKey) (readHeader summary')


commitsOf :: ByteString -> [ByteString]
commitsOf = either (const []) commits . readParcel


attachmentsOf :: ByteString -> [Attachment]
attachmentsOf = either (const []) attachments . readParcel
