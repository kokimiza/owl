-- | 署名を求める前に、書く内容と連名する主体を決める。
module Eyrie.Definition (draft, cosign, DraftError (..)) where

import Data.List.NonEmpty (NonEmpty)

import Data.Map.Strict qualified as Map

import Eyrie.Application (Draft (..), Signer)
import Eyrie.Commit (Enrollee)
import Eyrie.Document (Document, Plain)
import Eyrie.Format.Body (Typed)


-- | 本文は空にできない。付随情報がなければ 'Eyrie.Document.Null' を渡す。
draft :: NonEmpty (Typed Plain) -> Document Plain -> Draft
draft events info = Draft events info Map.empty


data DraftError = DuplicateSigner Enrollee
    deriving stock (Eq, Show)


-- | 同じ登録を二度指定しても、先の署名者を上書きしない。
cosign :: Enrollee -> Signer -> Draft -> Either DraftError Draft
cosign who signer proposed
    | Map.member who (besides proposed) = Left (DuplicateSigner who)
    | otherwise = Right proposed {besides = Map.insert who signer (besides proposed)}
