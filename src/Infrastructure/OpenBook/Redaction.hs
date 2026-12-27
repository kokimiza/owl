{- | 記録した自由記述の値の一覧と抹消（@owl redact@、設計書 9.15.3）。

抹消は、宣言（'Domain.Redaction.ValuesRedacted'）を正本に追記してから帳簿を開き直す。開くときに、宣言した値のうち
この端末のファイルに残っているものを消す（'Infrastructure.OpenBook.Session.openBook'）。途中で止まっても、次に開いたときに
続きを消す。
-}
module Infrastructure.OpenBook.Redaction
    ( RecordedValue (..)
    , recordedValues
    , sameTexts
    , ValueRedaction (..)
    , redactRecordedValues
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Evidence.RedactValues (redactValues)
import Application.Port.Evidence.RedactValues (RedactValuesRequest (..), SelectedValue (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec (Stored (..), TxBody (..))
import Infrastructure.Codec.Redactable (Slot (..), slotsOf)
import Infrastructure.OpenBook.Session
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..))


-- | Tx に記録した、抹消できる値の一つ。
data RecordedValue = RecordedValue {
    recordedIn :: Id 'KTx
    , recordedNumber :: Int
    , recordedField :: Text
    , recordedEvent :: Int
    -- ^ 値を持つイベントの、Tx の中の番号
    , recordedText :: Maybe Text
    -- ^ 抹消済みなら 'Nothing'
    , recordedBy :: DomainEvent
    }
    deriving stock (Eq, Show)


-- | Tx の値の一覧（番号の順）。
recordedValues :: OpenBook -> Id 'KTx -> [RecordedValue]
recordedValues b t = maybe [] (valuesIn t) (Map.lookup t (storedTxs (openedStored b)))


valuesIn :: Id 'KTx -> StoredTx -> [RecordedValue]
valuesIn t stored =
    [ RecordedValue
        t
        (slotNumber slot)
        (slotField slot)
        (slotEvent slot)
        (if slotNumber slot `Set.member` stxErased stored then Nothing else Just (slotText slot))
        event
    | slot <- slotsOf (map toStored events)
    , event <- take 1 (drop (slotEvent slot) events)
    ]
    where
        events = bodyEvents (stxBody stored)


{- | 選んだ値と同じ文字列を持つ、ほかの値。写しは自動では消さないので、確認のときに示す。
ponytail: 同じ文字列だけを探す。文の中に含まれる名前などは探さない（@owl find@ で探せる）
-}
sameTexts :: OpenBook -> NonEmpty RecordedValue -> [RecordedValue]
sameTexts b selected =
    [ v
    | (t, stored) <- Map.toList (storedTxs (openedStored b))
    , v <- valuesIn t stored
    , Just text <- [recordedText v]
    , text `Set.member` texts
    , (recordedIn v, recordedNumber v) `Set.notMember` chosen
    ]
    where
        texts = Set.fromList [text | Just text <- map recordedText (NE.toList selected)]
        chosen = Set.fromList [(recordedIn v, recordedNumber v) | v <- NE.toList selected]


data ValueRedaction
    = -- | 確認の前。許されることだけを確かめ、まだ何も変えていない
      ValuesPlanned
    | -- | 宣言を保存し、この端末の値を消した
      ValuesErased OpenBook
    | -- | 宣言は保存したが、この端末の値をまだ消せていない（次に開いたときに消す）
      ErasurePending StoreError


-- | 値を抹消する。@confirmed@ でなければ、許されるかの判断だけを行う。
redactRecordedValues
    :: OpenBook -> Bool -> NonEmpty RecordedValue -> Text -> IO (Either Failure ValueRedaction)
redactRecordedValues b confirmed values reason
    | confirmed =
        runUseCase b useCase >>= \case
            Left e -> pure (Left e)
            Right (saved, _) -> Right . either ErasurePending ValuesErased <$> reopenBook saved
    | otherwise = fmap (const ValuesPlanned) <$> planUseCase b useCase
    where
        useCase env state = redactValues (openedTxHistory b) env state (RedactValuesRequest (selected <$> values) reason)
        selected v =
            SelectedValue (recordedIn v) (recordedNumber v) (recordedField v) (recordedEvent v) (recordedBy v)
