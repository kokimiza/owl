module Main (main) where

import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec (hspec)

import Spec qualified


-- Windows のコンソール既定の文字コードに依存せず、日本語のテスト名を出力する。
-- 日本語のファイル名（税務調査向け一式）も扱えるよう、本体と同じく UTF-8 に固定する。
main :: IO ()
main = do
    setLocaleEncoding utf8
    setFileSystemEncoding utf8
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec Spec.spec
