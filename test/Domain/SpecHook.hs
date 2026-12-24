-- | Domain のテストは共有状態を持たない純粋なテストなので、並列に実行する（設計書 13.17）。
module Domain.SpecHook (hook) where

import Test.Hspec (Spec, parallel)


hook :: Spec -> Spec
hook = parallel
