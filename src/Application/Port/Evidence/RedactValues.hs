-- | 記録した自由記述の値の抹消の入出力（設計書 9.15.3）。
module Application.Port.Evidence.RedactValues
    ( RedactValuesRequest (..)
    , SelectedValue (..)
    , RedactValuesResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Domain.Event (DomainEvent)
import Domain.Shared.Id (Id, Kind (KTx))


-- | 選んだ値：記録した Tx・Tx の中の値の番号・欄の名前・値を持つイベントと、その Tx の中の番号。
data SelectedValue = SelectedValue {
    selectedTx :: Id 'KTx
    , selectedSlot :: Int
    , selectedField :: Text
    , selectedEventNumber :: Int
    , selectedEvent :: DomainEvent
    }
    deriving stock (Eq, Show)


data RedactValuesRequest = RedactValuesRequest {
    rvValues :: NonEmpty SelectedValue
    , rvReason :: Text
    }
    deriving stock (Eq, Show)


-- | 抹消を宣言した値の数。
newtype RedactValuesResponse = RedactValuesResponse {responseRedactedValues :: Int}
    deriving stock (Eq, Show)
