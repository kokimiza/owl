-- | 端末の間でコミットを渡す試験の、組み立て。
module Sharing
    ( taking
    , sending
    , sentTo
    , everythingIn
    , everythingFor
    , chain
    , onlyRoot
    , spoil
    , flooded
    )
where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Eyrie
import Eyrie.Format.Body
import Eyrie.Format.Commit (bodyOf)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing


taking :: Passbook -> [ByteString] -> IO (Imported () Permission Act Balances Problem)
taking r envelopes = importCommits r envelopes >>= outcome


-- | この要約を持つ相手に渡すもの。
everythingFor :: Passbook -> Set CommitId -> IO [ByteString]
everythingFor r theirs = carried <$> (envelopesFor r maxBound (lackedBy r theirs) >>= either (fail . show) pure)


-- | 先の記録が持ち、後の記録にないもの。
sending :: Passbook -> Passbook -> IO [ByteString]
sending from to = everythingFor from (summary to)


-- | このディスクの記録から、相手にないもの。
sentTo :: Passbook -> Disk -> IO [ByteString]
sentTo to disk = fst <$> onDisk disk (\store -> opening store >>= (`sending` to))


everythingIn :: Disk -> IO [ByteString]
everythingIn disk = fst <$> onDisk disk (\store -> opening store >>= (`everythingFor` Set.empty))


-- | 根だけの記録と、それに続く n 件の封筒。
chain :: Int -> IO ([ByteString], Disk)
chain n = do
    (_, base) <- onDisk emptyDisk founded
    envelopes <-
        fst <$> onDisk base \store -> do
            r <- opening store
            deposits n r >>= (`sending` r)
    pure (envelopes, base)


onlyRoot :: Disk -> Disk
onlyRoot disk = foldr dropFile disk [pathOf (bodyName (bodyOf c)) | c <- stored disk, not (isRoot c)]
    where
        isRoot c = case bodyContent (bodyOf c) of
            RootBody {} -> True
            _ -> False


-- | 最後のバイトを変える。
spoil :: ByteString -> ByteString
spoil bytes = BS.dropEnd 1 bytes <> BS.map (+ 1) (BS.takeEnd 1 bytes)


-- | 失効した端末が、根の上に n 件を書いた記録。
flooded :: Int -> IO (Passbook, Disk)
flooded n = do
    (_, base) <- onDisk emptyDisk founded
    flood <-
        fst <$> onDisk base \store -> do
            r <- opening store
            let
                writing earlier i = do
                    now <- earlier
                    at <- sole now
                    saysAs "deputy" (theDeputy r) now at (banking (Deposit 0 0 i) :| []) >>= outcome
            foldl' writing (pure r) [1 .. n] >>= (`sending` r)
    onDisk base \store -> do
        r <- opening store
        r' <- says r (dismissing r) >>= outcome
        recordNow <$> taking r' flood
