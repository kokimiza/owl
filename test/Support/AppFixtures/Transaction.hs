-- | 取引・消込・証憑の入力と、記録した帳簿。
module Support.AppFixtures.Transaction
    ( simpleLine
    , purchase
    , payment
    , Scenario (..)
    , scenario
    , clearingRequest
    , cleared
    , evidenceRequest
    , filled
    , purchaseTyped
    , mentions
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Env
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Resolve.Reference
import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookState, bookFacts, bookLedger)
import Domain.Book.Account (Side (..))
import Domain.Evidence (AcquisitionMethod (..), DocumentKind (..))
import Domain.Fact (FactKind (..))
import Domain.Policy (Treatment (..))
import Interface.Controller.Form (Form)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))
import Interface.Presenter.Notice (Notice (..))
import Support.AppFixtures.Book
import Support.AppFixtures.Env


-- | 明細表の 1 行（補助科目・部門・税区分・支払期日・取引先・摘要なし）。
simpleLine :: Side -> Text -> Integer -> TransactionLineRequest
simpleLine side account amount =
    TransactionLineRequest account Nothing side amount Nothing Nothing Nothing Nothing Nothing []


-- | 機材 100,000 円を未払金で購入（UC-003 の縮小版）。
purchase :: RecordTransactionRequest
purchase =
    RecordTransactionRequest {
        rtKind = Purchase
        , rtDate = fromGregorian 2027 2 10
        , rtDescription = "機材の購入"
        , rtCounterparty = Just "機材商事"
        , rtLines = simpleLine Debit "1111" 100000 :| [simpleLine Credit "2012" 100000]
        , rtTreatment = CapitalizePPE
        , rtReason = Just "事業用の機材として資産計上"
        , rtRecordReason = Just "請求書に基づき手入力"
        , rtEvidence = []
        , rtClearings = []
        , rtPost = True
        }


-- | 未払金のうち 60,000 円の支払（UC-004 の縮小版）。
payment :: RecordTransactionRequest
payment =
    purchase {
        rtKind = Payment
        , rtDate = fromGregorian 2027 2 28
        , rtDescription = "未払金の支払"
        , rtLines = simpleLine Debit "2012" 60000 :| [simpleLine Credit "1012" 60000]
        , rtTreatment = SettleOpenItem
        , rtReason = Just "未払金の一部支払"
        }


-- | 購入と支払を記録した帳簿。参照は最終状態での表示形式。
data Scenario = Scenario {
    scState :: BookState
    , scPurchase :: Text
    , scPayment :: Text
    , scPurchaseFact :: Text
    , scStalePurchase :: Text
    -- ^ 購入を記録した直後に応答された短縮 ID。支払の記録後には他の仕訳と衝突し得る
    }


scenario :: IO Scenario
scenario = do
    s <- bookCreated
    p <- expectCommitted (recordTransaction (envOn 2) s purchase)
    -- 記録した時点で一意な短縮 ID を正式な ID に確定させる（後で他の記録と衝突し得るため）
    purchaseEntry <-
        expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
    purchaseFact <-
        expectResolved (resolveFact (bookFacts (committedState p)) (responseFact (committedResponse p)))
    pay <- expectCommitted (recordTransaction (envOn 3) (committedState p) payment)
    paymentEntry <-
        expectResolved
            (resolveEntry (bookLedger (committedState pay)) (responseEntry (committedResponse pay)))
    let
        final = committedState pay
    pure
        Scenario {
            scState = final
            , scPurchase = displayEntryIn (bookLedger final) purchaseEntry
            , scPayment = displayEntryIn (bookLedger final) paymentEntry
            , scPurchaseFact = displayFactIn (bookFacts final) purchaseFact
            , scStalePurchase = responseEntry (committedResponse p)
            }


-- | 購入の未払金（貸方は 2 行目）に支払（借方は 1 行目）を 60,000 円充当する。
clearingRequest :: Scenario -> RecordClearingRequest
clearingRequest sc =
    ClearingRequest {
        crAccount = "2012"
        , crDate = fromGregorian 2027 2 28
        , crAllocations = [AllocationRequest (scPurchase sc <> "/2") (scPayment sc <> "/1") 60000]
        , crMemo = Nothing
        }


cleared :: IO (Scenario, Committed RecordClearingResponse)
cleared = do
    sc <- scenario
    c <- expectCommitted (recordClearing (envOn 4) (scState sc) (clearingRequest sc))
    pure (sc, c)


evidenceRequest :: Char -> RegisterEvidenceRequest
evidenceRequest c =
    EvidenceFileRequest {
        efHash = T.replicate 64 (T.singleton c)
        , efSize = 2048
        , efMediaType = "application/pdf"
        , efOriginalName = "invoice.pdf"
        , efKind = Invoice
        , efMethod = EmailAttachment
        , efSource = Just "billing@kizai.example"
        , efNote = Nothing
        , efScan = Nothing
        }


-- | 初期値の入力欄に、利用者の入力を重ねる（プレゼンテーション層のテスト用）。
filled :: Ord f => [(f, Text)] -> [(f, Text)] -> Form f
filled fields typed = Map.fromList typed `Map.union` Map.fromList fields


-- | 'purchase' と同じ取引を入力欄に打ち込んだもの。
purchaseTyped :: [(TransactionField, Text)]
purchaseTyped =
    [ (KindField, "仕入")
    , (DateField, "2027-02-10")
    , (DescriptionField, "機材の購入")
    , (CounterpartyField, "機材商事")
    , (LinesField, "借方|1111|100,000; 貸方|2012|100,000")
    , (TreatmentField, "有形固定資産計上")
    , (ReasonField, "事業用の機材として資産計上")
    , (ManualReasonField, "請求書に基づき手入力")
    , (PostField, "はい")
    ]


-- | 知らせのどこかの行が語を含む。
mentions :: Text -> Notice -> Bool
mentions word = any (word `T.isInfixOf`) . noticeLines
