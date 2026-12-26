-- | 'Infrastructure.Codec.CompactSpec' と同じ名前で、後ろの二つの欄の順だけが違う型。
module Infrastructure.Codec.CompactSpec.Reordered (Sample (..)) where

import Data.Text (Text)
import GHC.Generics (Generic)


data Sample = Sample {shared :: Text, later :: Int, earlier :: Int}
    deriving stock Generic
