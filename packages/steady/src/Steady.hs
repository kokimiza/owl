{- | crypton の純粋な計算を、一度に一つのスレッドだけに行わせる。

crypton は、書き換える作業領域を使う計算を、二重に走ってよいもの（'unsafeDupablePerformIO'）として純粋な関数に
見せている。同じ未計算の値を複数のコアが同時に求めたとき、または求めている途中のスレッドが止められ、残りを複数のコアが
引き継いだときに、まれに誤った値が返ることを確かめた（設計書 9.8.1）。ハッシュ・HMAC・HKDF・暗号化・署名・鍵交換の
どれでも起きる。引数を先に求めておいても防げない。原因は、@safe@ の C 呼び出しの扱いにある GHC の不具合とみられる
（GHC #27970・#28077）。

このパッケージの関数は、どれも 'exclusively' を通る。crypton の純粋な計算を、ほかから直接呼ばない（@ci/style.py@ で検査）。
-}
module Steady (exclusively) where

import Control.Exception (evaluate, mask_)
import GHC.IO (noDuplicate, unsafeDupablePerformIO)


{- | 値を、一つのスレッドだけで最後まで求める。求めるのは最も外側の構成子までなので、中身も求めた形にして渡す。

順序に意味がある。先に非同期例外を止めてから、計算を占有する（'noDuplicate'）。逆にすると（'unsafePerformIO' の中で
'mask_' を使う形）、占有してから例外を止めるまでの間に中断されたとき、残りが二重に再開されうる。
-}
exclusively :: a -> a
exclusively value = unsafeDupablePerformIO (mask_ (noDuplicate >> evaluate value))
{-# NOINLINE exclusively #-}
