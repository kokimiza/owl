{- | 記録した自由記述の値の一覧と抹消（@owl redact@、設計書 9.15.3）。

抹消は、宣言（'Domain.Redaction.ValuesRedacted'）を正本に追記してから帳簿を開き直す。宣言した値は、開いた帳簿の
どこにも現れない。この端末のファイルからは、すべての端末が宣言を受け取ってから、開くときに消す
（'Infrastructure.OpenBook.Session.openBook'、9.15.4）。途中で止まっても、次に開いたときに続きを消す。
-}
module Infrastructure.OpenBook.Redaction
    ( RecordedValue (..)
    , recordedValues
    , sameTexts
    , ValueRedaction (..)
    , redactRecordedValues
    , PendingRedaction (..)
    , pendingRedactions
    , ErasureHold (..)
    )
where

import Data.List (union)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Eyrie (ValueRef (..))

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Evidence.RedactValues (redactValues)
import Application.Port.Evidence.RedactValues (RedactValuesRequest (..), SelectedValue (..))
import Domain.Book (TxHeader (..))
import Domain.Book.Erasure (ErasureHold (..))
import Domain.Book.State (bookRedactions)
import Domain.Event (DomainEvent)
import Domain.Redaction (isValueRedacted)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), TxBody (..))
import Infrastructure.Codec.Redactable (Slot (..), slotsOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (pendingInLineage)
import Infrastructure.Store.Tx
    ( PendingRedaction (..)
    , StoredBook (..)
    , StoredTx (..)
    , pendingRedactionsOf
    )


-- | Tx に記録した、抹消できる値の一つ。
data RecordedValue = RecordedValue {
    recordedIn :: Id 'KTx
    , recordedNumber :: Int
    , recordedField :: Text
    , recordedEvent :: Int
    -- ^ 値を持つイベントの、Tx の中の番号
    , recordedText :: Maybe Text
    -- ^ 抹消を宣言していれば 'Nothing'
    , recordedBy :: DomainEvent
    }
    deriving stock (Eq, Show)


-- | Tx の値の一覧（番号の順）。
recordedValues :: OpenBook -> Id 'KTx -> [RecordedValue]
recordedValues b t = case openedChronicle b of
    Nothing -> maybe [] (valuesIn t) (Map.lookup t (storedTxs (openedStored b)))
    Just chronicle -> case Map.lookup t (commitIds chronicle) of
        Just commit ->
            [ RecordedValue
                t
                (slotNumber slot)
                (slotField slot)
                (slotEvent slot)
                ( if isValueRedacted t (slotNumber slot) (bookRedactions (openedState b))
                    || ValueRef commit (slotNumber slot) `Set.member` readWithout chronicle
                    then Nothing
                    else Just (slotText slot)
                )
                event
            | (header, events) <- transcript chronicle
            , txId header == t
            , slot <- slotsOf (map toStored events)
            , event <- take 1 (drop (slotEvent slot) events)
            ]
        Nothing -> []


valuesIn :: Id 'KTx -> StoredTx -> [RecordedValue]
valuesIn t stored =
    [ RecordedValue
        t
        (slotNumber slot)
        (slotField slot)
        (slotEvent slot)
        ( if slotNumber slot `Set.member` (stxErased stored <> stxConcealed stored)
            then Nothing
            else Just (slotText slot)
        )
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
    | t <- transactionsOf b
    , v <- recordedValues b t
    , Just text <- [recordedText v]
    , text `Set.member` texts
    , (recordedIn v, recordedNumber v) `Set.notMember` chosen
    ]
    where
        texts = Set.fromList [text | Just text <- map recordedText (NE.toList selected)]
        chosen = Set.fromList [(recordedIn v, recordedNumber v) | v <- NE.toList selected]


transactionsOf :: OpenBook -> [Id 'KTx]
transactionsOf b = case openedChronicle b of
    Just chronicle -> Set.toList (Set.fromList [txId header | (header, _) <- transcript chronicle])
    Nothing -> Map.keys (storedTxs (openedStored b))


data ValueRedaction
    = -- | 確認の前。許されることだけを確かめ、まだ何も変えていない
      ValuesPlanned
    | -- | 宣言を保存し、値を使えなくした。この端末のファイルから、まだ消せない理由（なければ消した）
      ValuesErased OpenBook [ErasureHold]
    | -- | 宣言は保存したが、この端末の値をまだ消せていない（次に開いたときに消す）
      ErasurePending StoreError


-- | 値を抹消する。@confirmed@ でなければ、許されるかの判断だけを行う。
redactRecordedValues
    :: OpenBook -> Bool -> NonEmpty RecordedValue -> Text -> IO (Either Failure ValueRedaction)
redactRecordedValues b confirmed values reason
    | confirmed =
        runUseCase b useCase >>= \case
            Left e -> pure (Left e)
            Right (saved, _) ->
                Right
                    <$> (reopenBook saved >>= either (pure . ErasurePending) (\book -> ValuesErased book <$> holdsOn book))
    | otherwise = fmap (const ValuesPlanned) <$> planUseCase b useCase
    where
        useCase env state = redactValues (openedTxHistory b) env state (RedactValuesRequest (selected <$> values) reason)
        chosen = Set.fromList [(recordedIn v, recordedNumber v) | v <- NE.toList values]
        holdsOn book = do
            waiting <- pendingRedactions book
            pure
                (foldl' union [] ([holds | (WaitingValues slots, holds) <- waiting, any (`Set.member` chosen) slots]))
        selected v =
            SelectedValue (recordedIn v) (recordedNumber v) (recordedField v) (recordedEvent v) (recordedBy v)


{- | 宣言した抹消のうち、この端末のファイルに残っている値と、消せない理由のある原本。理由とともに返す（9.15.4）。
原本は保存先を読まないので、消してよくなったものは含まない。
-}
pendingRedactions :: OpenBook -> IO [(PendingRedaction, [ErasureHold])]
pendingRedactions b = case (openedLineage b, openedChronicle b) of
    (Just held, Just chronicle) -> pendingInLineage (Id (openedPeer b)) held chronicle
    _ -> pendingRedactionsOf (openedKeys b) (openedRoot b) (openedPeer b) (openedStored b)
