-- | 署名を求める前に、書く内容と連名する主体を決める。
module Eyrie.Definition (Definition (..), application, withCodec, draft, cosign, DraftError (..)) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map

import Eyrie.Application (Application, Draft (..), Entry, FastCodec, Signer, ValueRef)
import Eyrie.Commit (Control, Enrollee, Principal)
import Eyrie.Digest (standardDigests)
import Eyrie.Document (Document, Plain)
import Eyrie.Format.Body (Typed)
import Eyrie.Format.Signature (Checked, Signature, SignedMessage)
import Eyrie.Judge (Rules)

import Eyrie.Application qualified as Internal


-- | アプリケーションが定めるイベントの意味。抹消できる値は参照だけを渡す。
data Definition permission event = Definition {
    decodeEvent :: Typed ValueRef -> Maybe event
    , controlOf :: event -> Maybe (Control permission)
    , reliesOn :: Entry event -> Map Principal (Set permission)
    , erases :: event -> Set ValueRef
    , checkSignature :: event -> SignedMessage -> Signature -> Checked
    }


-- | 標準のダイジェストを使い、写しは作らない。
application
    :: Rules permission (Entry event) state violation
    -> Definition permission event
    -> Application permission event state violation
application rules definition =
    Internal.Application {
        Internal.ruling = rules
        , Internal.decodeEvent = decodeEvent definition
        , Internal.controlOf = controlOf definition
        , Internal.reliesOn = reliesOn definition
        , Internal.erases = erases definition
        , Internal.checkSignature = checkSignature definition
        , Internal.digests = standardDigests
        , Internal.copying = Nothing
        }


-- | 検証済みの写しを使う。イベントの意味を変えない符号化を指定する。
withCodec
    :: FastCodec permission event
    -> Application permission event state violation
    -> Application permission event state violation
withCodec codec app = app {Internal.copying = Just codec}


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
