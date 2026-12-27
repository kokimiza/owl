-- | 取引情報と仕訳明細表の一括記録（要件 7.1, UX-018）：リクエストとレスポンス（Port）。
module Application.Port.Transaction.RecordTransaction
    ( TransactionLineRequest (..)
    , ClearingTargetRequest (..)
    , RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Input (TagRequest)
import Domain.Book.Account (Side)
import Domain.Fact (FactKind)
import Domain.Policy (Treatment)
import Domain.Tax.LineRateService (LineTaxInput)


-- | 仕訳明細表の 1 行。科目・補助科目はコード、部門はコードまたは名称、取引先は名称で指定する。
data TransactionLineRequest = TransactionLineRequest {
    tlAccount :: Text
    , tlSubaccount :: Maybe Text
    , tlSide :: Side
    , tlAmount :: Integer
    , tlCounterparty :: Maybe Text
    -- ^ 空なら取引情報の取引先を使う
    , tlDepartment :: Maybe Text
    , tlTax :: Maybe LineTaxInput
    -- ^ 税率を省けば、取引日の規則から選ぶ
    , tlDueDate :: Maybe Day
    , tlMemo :: Maybe Text
    , tlTags :: [TagRequest]
    -- ^ 拠点・部門・分析軸への割当。部門の欄と両方に部門を書けば拒否する
    }
    deriving stock (Eq, Show)


-- | 今回の明細で消し込む既存明細。明細番号は仕訳明細表の 1 始まり。
data ClearingTargetRequest = ClearingTargetRequest {
    ctAccount :: Text
    , ctOrigination :: Text
    -- ^ 発生側の既存明細（@JE-xxxxxxxx/n@）
    , ctLine :: Int
    , ctAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 取引を一つの操作で記録する。事実・判断・仕訳は別々の記録として作られる。
data RecordTransactionRequest = RecordTransactionRequest {
    rtKind :: FactKind
    , rtDate :: Day
    , rtDescription :: Text
    , rtCounterparty :: Maybe Text
    -- ^ 取引先の名称。同じ名称の有効な取引先があれば参照し、なければ同じ Tx で登録する
    , rtLines :: NonEmpty TransactionLineRequest
    , rtTreatment :: Treatment
    , rtReason :: Maybe Text
    -- ^ 会計判断の理由。省略時はドメインが既定理由を使えるかを判断する
    , rtRecordReason :: Maybe Text
    -- ^ 手入力の理由。証憑なしで確定する例外時だけ必須
    , rtEvidence :: [Text]
    , rtClearings :: [ClearingTargetRequest]
    , rtPost :: Bool
    }
    deriving stock (Eq, Show)


data RecordTransactionResponse = RecordTransactionResponse {
    responseFact :: Text
    , responseDecision :: Text
    , responseEntry :: Text
    , responsePosted :: Bool
    }
    deriving stock (Eq, Show)
