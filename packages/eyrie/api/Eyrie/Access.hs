-- | 記録の中の一点で、権限と封筒の鍵名を調べる。
module Eyrie.Access (authorityAt, keyNameAt, HeaderFailure (..), selectedUses) where

import Data.Map.Strict (Map)

import Eyrie.Application (ruling)
import Eyrie.Commit (CommitId, KeyName, Principal)
import Eyrie.Format.Envelope (headerKey, readHeader)
import Eyrie.Judge (authorityOf, chosen)
import Eyrie.Judge.Authority (Authority)
import Eyrie.Offer (Batch (..), OfferFailure, envelopesFor)
import Eyrie.Record (CommitRef, Record, application, calculated, refersTo)


-- | 指定した点の権限。追記時には改めて権限を確かめる。
authorityAt
    :: Ord permission
    => Record s permission event state violation
    -> CommitRef s
    -> Maybe (Authority permission)
authorityAt record = authorityOf (calculated record) . refersTo


data HeaderFailure
    = CannotOffer OfferFailure
    | UnreadableHeader
    | DifferentKeys
    | WithheldEnvelope
    deriving stock (Eq, Show)


-- | 送れる封筒の鍵名を調べる。抹消のため渡せない封筒は欠落と区別する。
keyNameAt
    :: Record s permission event state violation
    -> CommitRef s
    -> IO (Either HeaderFailure (Maybe KeyName))
keyNameAt record ref = do
    offered <- envelopesFor record maxBound [refersTo ref]
    pure case offered of
        Left failure -> Left (CannotOffer failure)
        Right batch
            | not (null (withheld batch)) || not (null (remaining batch)) -> Left WithheldEnvelope
            | otherwise -> case traverse (fmap headerKey . readHeader) (carried batch) of
                Left _ -> Left UnreadableHeader
                Right [] -> Right Nothing
                Right (key : keys)
                    | all (== key) keys -> Right (Just key)
                    | otherwise -> Left DifferentKeys


-- | 一度だけ使える主体について、この記録を開く際に指定した選択。
selectedUses :: Record s permission event state violation -> Map Principal CommitId
selectedUses = chosen . ruling . application
