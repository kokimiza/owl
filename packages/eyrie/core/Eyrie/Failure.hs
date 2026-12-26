-- | 封筒と本文を読めない理由、書けない理由（FR-EYR-026）。鍵・本文・値の中身は持たない（FR-EYR-097）。
module Eyrie.Failure
    ( Unreadable (..)
    , Novelty (..)
    , Fault (..)
    , Unwritable (..)
    )
where

import Data.Text (Text)
import Data.Word (Word8)

import Eyrie.Commit (DigestName, KeyName)


data Unreadable
    = -- | 壊れてはいない。この版の eyrie が知らないだけである（NFR-EYR-008）
      Newer Novelty
    | -- | 別の記録の封筒
      OtherRecord
    | -- | 封筒が求める鍵ではない
      WrongKey KeyName
    | -- | 認証に失敗した。改変か、破損か、用途の違う封筒
      NotAuthentic
    | Broken Fault
    deriving stock (Eq, Show)


data Novelty
    = FormatVersion Word8
    | CipherSuite Word8
    | PaddingRule Word8
    | DigestMethod DigestName
    | ValueHash Text
    | MergeRule Text
    | RecordFormat Text
    deriving stock (Eq, Show)


data Fault
    = NotAnEnvelope
    | CutShort
    | BadPadding
    | BadLength
    | NotCanonical
    | TooDeep
    | Misshapen
    | -- | 見出しと本文で、名前か記録が違う
      NameDiffers
    | -- | 抹消できる値の数か、ハッシュが合わない
      ValuesDiffer
    deriving stock (Eq, Show)


data Unwritable
    = -- | 書いても読み戻せない
      WouldNotRead Unreadable
    | -- | 実際の大きさと上限
      TooLarge Int Int
    | CipherRefused
    deriving stock (Eq, Show)
