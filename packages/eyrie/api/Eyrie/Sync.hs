-- | 端末間で届いた記録と、鍵を取り込んだ後の再検査を区別する。
module Eyrie.Sync
    ( Delivery (..)
    , DeliveryResult (..)
    , afterDelivery
    , greet
    , greetUnregistered
    , respond
    , receiveParcel
    , receiveParcelUnregistered
    , Greeted (..)
    , Asking (..)
    , Received (..)
    , ShareFailure (..)
    )
where

import Eyrie.Import (ImportFailure, Imported, importCommits, recordNow)
import Eyrie.Record (Done (..))
import Eyrie.Share


-- | 利用側の鍵の置き場に新しい鍵が増えたか。
data Delivery = KeysAdded | NoKeysAdded


data DeliveryResult s permission event state violation
    = ReceivedOnly (Received s permission event state violation)
    | Rechecked
        (Received s permission event state violation)
        (Imported s permission event state violation)
    | RecheckFailed (Received s permission event state violation) ImportFailure


-- | 鍵が増えた場合は保留を再検査する。再検査に失敗しても、受信済みの結果と警告は残す。
afterDelivery
    :: (Eq violation, Ord permission)
    => Done (Received s permission event state violation)
    -> Delivery
    -> IO (Done (DeliveryResult s permission event state violation))
afterDelivery (Done received notices) NoKeysAdded = pure (Done (ReceivedOnly received) notices)
afterDelivery (Done received notices) KeysAdded = do
    checked <- importCommits (recordNow (imported received)) []
    pure case checked of
        Left failure -> Done (RecheckFailed received failure) notices
        Right (Done again further) -> Done (Rechecked received again) (notices <> further)
