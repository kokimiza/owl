{- | 利用者のラベル（設計書 6.14.1、FR-VER-001）。Tx に利用者が付ける名前で、参照（@owl diff filed-2027@ など）に使う。

名前は一度付けたら別の Tx へ移せない（訂正は別の名前で行う）。別の系列で同じ名前が別の Tx に付いた場合は、
どちらも残し、参照の解決で曖昧として拒否する（誤った Tx を指さない）。
-}
module Domain.Label
    ( LabelName
    , mkLabelName
    , labelNameText
    , LabelState
    , emptyLabels
    , findLabel
    , allLabels
    , LabelCommand (..)
    , LabelEvent (..)
    , LabelError (..)
    , decide
    , applyEvent
    )
where

import Data.Char (isAlphaNum)
import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Validation (check, toEither)


-- | ラベルの名前。
newtype LabelName = LabelName Text
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 1〜64 文字の文字・数字・@-@・@_@・@.@。参照の他の書式（@TX-…@・@close/…@・@\@日時@）と、
コマンドの選択肢（先頭の @-@）に見えるものは使えない。
-}
mkLabelName :: Text -> Either LabelError LabelName
mkLabelName raw
    | T.null raw || T.length raw > 64 = invalid
    | not (T.all allowed raw) = invalid
    | "-" `T.isPrefixOf` raw || "tx-" `T.isPrefixOf` T.toLower raw = invalid
    | otherwise = Right (LabelName raw)
    where
        invalid = Left (LabelNameInvalid raw)
        allowed c = isAlphaNum c || c `elem` ['-', '_', '.']


labelNameText :: LabelName -> Text
labelNameText (LabelName t) = t


-- | 名前ごとの、付けた Tx。付けた順は持たない（届いた順で状態を変えない）。
newtype LabelState = LabelState (Map LabelName (Set (Id 'KTx)))
    deriving stock (Data, Eq, Generic, Show)


emptyLabels :: LabelState
emptyLabels = LabelState Map.empty


-- | 名前が指す Tx。別の系列で同じ名前が付いていれば複数になる。
findLabel :: LabelName -> LabelState -> [Id 'KTx]
findLabel name (LabelState m) = maybe [] Set.toAscList (Map.lookup name m)


allLabels :: LabelState -> [(LabelName, [Id 'KTx])]
allLabels (LabelState m) = Map.toList (Set.toAscList <$> m)


data LabelCommand = AttachLabel LabelName (Id 'KTx)
    deriving stock (Data, Eq, Generic, Show)


data LabelEvent = LabelAttached LabelName (Id 'KTx)
    deriving stock (Data, Eq, Generic, Show)


data LabelError
    = -- | 名前の形が不正（空・長すぎる・使えない文字・参照の書式と紛らわしい）
      LabelNameInvalid Text
    | -- | 既に付いている名前
      LabelTaken LabelName [Id 'KTx]
    | -- | 帳簿にない Tx
      UnknownLabelTarget (Id 'KTx)
    deriving stock (Data, Eq, Generic, Show)


-- | ラベルを付ける。@known@ は帳簿にある Tx か。
decide :: (Id 'KTx -> Bool) -> LabelCommand -> LabelState -> Either [LabelError] [LabelEvent]
decide known (AttachLabel name tx) state =
    toEither $
        [LabelAttached name tx]
            <$ ( check (known tx) (UnknownLabelTarget tx)
                    *> check (null attached) (LabelTaken name attached)
               )
    where
        attached = findLabel name state


applyEvent :: LabelState -> LabelEvent -> LabelState
applyEvent (LabelState m) (LabelAttached name tx) = LabelState (Map.insertWith Set.union name (Set.singleton tx) m)
