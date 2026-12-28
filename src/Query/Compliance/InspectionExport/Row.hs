-- | 税務調査向け一式の証憑の行：対象の選び方・検証結果・要確認の理由（設計書 6.20.8、FR-INS-001）。
module Query.Compliance.InspectionExport.Row
    ( inspectionRows
    , InspectionRow (..)
    , uuidText
    , documentKindLabel
    , verificationLabel
    , withheld
    , copiedResult
    , incompleteReason
    , undatedReason
    , reviewReasonsOf
    )
where

import Data.List (sortOn)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)

import Data.UUID.Types qualified as UUID

import Domain.Book (BookState)
import Domain.Evidence
    ( DocumentFields (..)
    , DocumentKind (..)
    , FieldReading (..)
    , evidenceId
    , evidenceKind
    , isUnconfirmed
    , readField
    )
import Domain.Preservation (PreservationProfile (ElectronicTransactionPreservation))
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id (Id (..))
import Query.EvidenceSearch (EvidenceSearchView (..), profileOf, projectAll)

import Domain.Storage qualified as S


inspectionRows :: DateRange -> BookState -> [EvidenceSearchView]
inspectionRows period state =
    sortOn
        (\row -> (transactionDay row, counterparty row, evidenceId (original row)))
        (filter inPeriod (projectAll state))
    where
        inPeriod row =
            profileOf state (original row) == ElectronicTransactionPreservation
                && all (containsDay period) (transactionDay row)


data InspectionRow = InspectionRow EvidenceSearchView [S.StorageId] Text S.VerificationResult


uuidText :: Id k -> Text
uuidText (Id i) = UUID.toText i


documentKindLabel :: DocumentKind -> Text
documentKindLabel = \case
    Invoice -> "請求書"
    Receipt -> "領収書"
    CreditNote -> "貸方通知書（返品・値引き等）"
    DebitNote -> "借方通知書"
    DeliveryNote -> "納品書"
    Contract -> "契約書"
    PurchaseOrder -> "発注書"
    BankStatement -> "銀行明細"
    CardStatement -> "カード明細"
    PaymentNotice -> "支払通知書"
    OtherBusinessDocument other -> "その他の書類：" <> other


verificationLabel :: S.VerificationResult -> Text
verificationLabel = \case
    S.Passed -> "検証済み（原本のハッシュが記録と一致）"
    S.Failed S.HashMismatch -> "検証失敗：原本の内容が記録と一致しない（改変または破損の疑い）"
    S.Failed S.ObjectNotFound -> "欠落：原本が見つからない"
    S.Failed S.AccessDenied -> "検証失敗：原本を読めない（権限）"
    S.Failed S.StorageUnreachable -> "検証失敗：保存先に接続できない"
    S.Failed S.ReadError -> "検証失敗：原本の読み取りエラー"
    S.Failed (S.OtherFailure detail) -> "検証失敗：" <> detail
    S.NotPerformed reason
        | reason == undatedReason -> "未実施：取引年月日が未確認のため対象期間に含めていない"
        | reason == incompleteReason -> "要確認：金額または取引先名が未確認"
        | otherwise -> "未実施：" <> reason


{- | 原本を写さない理由。取引年月日が未確認の証憑は、対象期間のものと断定せず、一覧にだけ残す。
期間に入るか分からない原本を、期間のものとして渡さないため。
-}
withheld :: EvidenceSearchView -> Maybe S.VerificationResult
withheld view
    | isNothing (transactionDay view) = Just (S.NotPerformed undatedReason)
    | otherwise = Nothing


-- | 原本を写せたときの検証結果。金額か取引先名が未確認なら、検証済みとはしない。
copiedResult :: EvidenceSearchView -> S.VerificationResult
copiedResult view
    | isJust (amount view) && isJust (counterparty view) = S.Passed
    | otherwise = S.NotPerformed incompleteReason


undatedReason, incompleteReason :: Text
undatedReason = "UnconfirmedDate"
incompleteReason = "IncompleteFields"


-- | 要確認・欠落の日本語の理由（隠さない）。
reviewReasonsOf :: BookState -> InspectionRow -> [Text]
reviewReasonsOf _state (InspectionRow view _sources _file result) =
    ["取引年月日が未確認" | Nothing <- [transactionDay view]]
        <> ["金額が未確認" | Nothing <- [amount view]]
        <> ["取引先名が未確認" | Nothing <- [counterparty view]]
        <> [ verificationLabel result
           | result /= S.Passed
           ]
        <> [ "発行者が未確認"
           | isUnconfirmed (readField dfIssuer e)
           ]
        <> [ "受領者が未確認"
           | isUnconfirmed (readField dfRecipient e)
           ]
        <> [ "消費税額の内訳が未記録"
           | evidenceKind e == Invoice
           , NotRecorded <- [readField dfTaxBreakdown e]
           ]
    where
        e = original view
