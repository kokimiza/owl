{- | Compute a cryptographic result on one thread, from start to end.

crypton's pure functions make @safe@ foreign calls under
'unsafeDupablePerformIO'. When such a value is evaluated by several threads at
once, or interrupted and then resumed, GHC can return a wrong result (GHC
#27970 and #28077). See @docs/crypton-shared-evaluation.md@.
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
