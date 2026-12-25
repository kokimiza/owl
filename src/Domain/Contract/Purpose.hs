-- | 支払いの用途。法令の規則の値にも使うので、契約の型から分けて置く。
module Domain.Contract.Purpose (SettlementPurpose (..)) where

import Data.Data (Data)
import GHC.Generics (Generic)


-- | 支払いを何に充てたか。
data SettlementPurpose = Fees | Interest | Principal
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)
