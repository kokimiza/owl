{-# LANGUAGE OrPatterns #-}

-- | 書類の種類・取得の方法・記載事項の値オブジェクト（設計書 6.4.2・6.21.5）。
module Domain.Evidence.Document
    ( DocumentKind (..)
    , AcquisitionMethod (..)
    , ScanColor (..)
    , ScanInfo (..)
    , Acquisition (..)
    , DocumentFields (..)
    , noDocumentFields
    , TaxRateAmount (..)
    , standardDocumentKinds
    , documentKindCode
    , documentKindFromCode
    , otherDocumentPrefix
    , validScan
    )
where

import Control.Monad (guard)
import Data.Data (Data)
import Data.List (find)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Shared.Actor (Actor)
import Domain.Shared.Money (Money)
import Domain.Shared.Text (isBlank)


-- | 書類の業務上の種類（FR-EVD-001）。法令上の保存区分（6.20）とは別に持つ。
data DocumentKind
    = Invoice
    | Receipt
    | -- | 返品・値引き等の通知書（貸方）
      CreditNote
    | -- | 返品・値引き等の通知書（借方）
      DebitNote
    | DeliveryNote
    | Contract
    | PurchaseOrder
    | BankStatement
    | CardStatement
    | PaymentNotice
    | OtherBusinessDocument Text
    deriving stock (Data, Eq, Generic, Show)


-- | 原本の取得経路（FR-EVD-001）。保存区分の判定の入力になる。拡張子やメディアタイプからは決めない。
data AcquisitionMethod
    = ElectronicTransaction
    | EmailAttachment
    | EmailBody
    | WebDownload
    | EInvoice
    | PaperOriginal
    | ScannedPaper
    | ManualImport
    | ExternalSystemImport
    | OtherAcquisition Text
    deriving stock (Data, Eq, Generic, Show)


-- | スキャンの色調（スキャナ保存の評価、設計書 6.20.9）。
data ScanColor = ColorScan | GrayscaleScan
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 紙の原本をスキャンしたときの読み取りの事実（FR-SCN-001）。

スキャンの日時・入力者は 'Acquisition' の取得日時・取得者が持ち、ここには読み取りの条件だけを持つ。
分からない項目は 'Nothing' とし、評価では要確認にする（満たしたことにはしない）。
令和 6 年 1 月 1 日以後は解像度・階調・大きさに関する情報の保存自体は要件でないが、
読み取りの基準（解像度・階調）を評価するために記録できるようにする。
-}
data ScanInfo = ScanInfo {
    scanResolutionDpi :: Maybe Int
    , scanGradationLevels :: Maybe Int
    -- ^ 赤・緑・青（一般書類は白から黒まで）の階調数
    , scanColor :: Maybe ScanColor
    , scanDocumentSize :: Maybe Text
    -- ^ 紙の原本の大きさ（例：A4）
    , scanDevice :: Maybe Text
    -- ^ スキャンの方法・機器（例：複合機、スマートフォン）
    }
    deriving stock (Data, Eq, Generic, Show)


data Acquisition = Acquisition {
    acquisitionMethod :: AcquisitionMethod
    , acquiredAt :: UTCTime
    , acquiredBy :: Actor
    , acquisitionSource :: Maybe Text
    -- ^ 取得元（送信者・URL など）
    , acquisitionScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（'ScannedPaper' のときだけ）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 書類の記載事項（FR-EVD-010）。記載のないものは 'Nothing'。
data DocumentFields = DocumentFields {
    dfTransactionDate :: Maybe Day
    , dfIssueDate :: Maybe Day
    , dfAmount :: Maybe Money
    , dfCounterpartyName :: Maybe Text
    , dfIssuer :: Maybe Text
    , dfRecipient :: Maybe Text
    , dfRegistrationNumber :: Maybe Text
    -- ^ 適格請求書発行事業者の登録番号（記載のまま）
    , dfContent :: Maybe Text
    -- ^ 取引内容（適格請求書の記載事項、FR-TAX-011）
    , dfTaxBreakdown :: Maybe [TaxRateAmount]
    -- ^ 税率ごとの対価の額と消費税額等（同上）
    }
    deriving stock (Data, Eq, Generic, Show)


noDocumentFields :: DocumentFields
noDocumentFields = DocumentFields Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing


-- | 税率ごとの対価の額（税抜）と消費税額等（FR-TAX-011）。
data TaxRateAmount = TaxRateAmount {
    traRate :: Rational
    , traTaxableAmount :: Money
    , traTaxAmount :: Money
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 自由記述を除く書類の種類。構成子を足したら、ここにも足す（全構成子との対応はテストで確かめる）。
standardDocumentKinds :: [DocumentKind]
standardDocumentKinds =
    [ Invoice
    , Receipt
    , CreditNote
    , DebitNote
    , DeliveryNote
    , Contract
    , PurchaseOrder
    , BankStatement
    , CardStatement
    , PaymentNotice
    ]


-- | 言語に依存しない書類の種類の語（規則のデータ・書き出し・入力で共有する）。
documentKindCode :: DocumentKind -> Text
documentKindCode = \case
    Invoice -> "invoice"
    Receipt -> "receipt"
    CreditNote -> "credit-note"
    DebitNote -> "debit-note"
    DeliveryNote -> "delivery-note"
    Contract -> "contract"
    PurchaseOrder -> "purchase-order"
    BankStatement -> "bank-statement"
    CardStatement -> "card-statement"
    PaymentNotice -> "payment-notice"
    OtherBusinessDocument other -> otherDocumentPrefix <> other


documentKindFromCode :: Text -> Maybe DocumentKind
documentKindFromCode code = case T.stripPrefix otherDocumentPrefix code of
    Just other -> OtherBusinessDocument (T.strip other) <$ guard (not (isBlank other))
    Nothing -> find ((== code) . documentKindCode) standardDocumentKinds


otherDocumentPrefix :: Text
otherDocumentPrefix = "other:"


-- | スキャン情報はスキャンした原本にだけ付け、解像度・階調は分かれば正の値にする。
validScan :: Acquisition -> Bool
validScan acquisition = case acquisitionScan acquisition of
    Nothing -> True
    Just scan ->
        acquisitionMethod acquisition == ScannedPaper
            && all (> 0) (scanResolutionDpi scan)
            && all (> 0) (scanGradationLevels scan)
            && all named (scanDocumentSize scan)
            && all named (scanDevice scan)
    where
        named = not . isBlank
