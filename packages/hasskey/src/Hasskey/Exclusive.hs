{- | Compute a cryptographic result on one thread, from start to end.

crypton exposes computations that write to a scratch buffer as pure
functions, on the assumption that running one twice, or resuming one that was
interrupted, is harmless. With crypton 2.3.0 on GHC 9.14.1 it is not: such a
value can come out wrong. See @docs/crypton-shared-evaluation.md@.
-}
module Hasskey.Exclusive (exclusively) where

import Control.Exception (evaluate, mask_)
import GHC.IO (noDuplicate, unsafeDupablePerformIO)


{- | Evaluate a value to its outermost constructor, so pass one whose fields are
already evaluated at that point.

The order matters: asynchronous exceptions are masked first and the evaluation
is claimed second. The other way round ('unsafePerformIO' around 'mask_')
leaves a gap in which an interrupted evaluation can be resumed twice.
-}
exclusively :: a -> a
exclusively value = unsafeDupablePerformIO (mask_ (noDuplicate >> evaluate value))
{-# NOINLINE exclusively #-}
