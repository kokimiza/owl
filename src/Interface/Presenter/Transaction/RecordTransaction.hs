-- | プレゼンター：取引の記録の確認画面と応答（要件 7.1、UX-006）。
module Interface.Presenter.Transaction.RecordTransaction
    ( presentRecorded
    , presentTransactionConfirmation
    )
where

import Data.Foldable (toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Transaction.RecordTransaction
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (LineTax (..), calculateTaxAmount)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token
    ( listSeparator
    , sideTokens
    , spaceSeparator
    , taxInclusiveTokens
    , taxTreatmentTokens
    , tokenOf
    )
import Interface.Catalog.Transaction.RecordTransaction
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRecorded :: Language -> RecordTransactionResponse -> Notice
presentRecorded lang r =
    Notice
        Succeeded
        [recordedText lang (responseFact r) (responseDecision r) (responseEntry r) (responsePosted r)]


-- | 記録前の確認：明細・貸借合計・差額・税額・証憑・消込対象・下書きか確定か。
presentTransactionConfirmation :: Language -> RecordTransactionRequest -> [Text]
presentTransactionConfirmation lang request =
    [confirmTitleText lang]
        <> map (confirmLineText lang . lineText) lines'
        <> [ confirmDebitTotalText lang debitTotal
           , confirmCreditTotalText lang creditTotal
           , confirmDifferenceText lang (debitTotal - creditTotal)
           , confirmTaxTotalText lang taxTotal
           , confirmEvidenceText lang (listed (rtEvidence request))
           , confirmClearingsText lang (listed (map clearingText (rtClearings request)))
           , if rtPost request then confirmPostText lang else confirmDraftText lang
           , confirmHintText lang
           ]
    where
        lines' = toList (rtLines request)
        total side = sum [tlAmount line | line <- lines', tlSide line == side]
        debitTotal = total Debit
        creditTotal = total Credit
        taxTotal =
            sum
                [ maybe (calculateTaxAmount tax (tlAmount line)) id (lineTaxAmount tax)
                | line <- lines'
                , Just tax <- [tlTax line]
                ]
        listed values
            | null values = mempty
            | otherwise = T.intercalate (T.singleton listSeparator <> spaceSeparator) values
        clearingText c =
            T.unwords [ctAccount c, ctOrigination c, T.show (ctLine c), groupDigits (ctAmount c)]
        lineText line =
            T.unwords $
                [ tokenOf sideTokens (tlSide line)
                , tlAccount line
                , groupDigits (tlAmount line)
                ]
                    <> catMaybes
                        [ tlSubaccount line
                        , tlDepartment line
                        , taxText line <$> tlTax line
                        , T.show <$> tlDueDate line
                        , tlCounterparty line
                        , tlMemo line
                        ]
        taxText line tax =
            T.unwords
                [ tokenOf taxTreatmentTokens (lineTaxTreatment tax)
                , tokenOf taxInclusiveTokens (lineTaxInclusive tax)
                , groupDigits (maybe (calculateTaxAmount tax (tlAmount line)) id (lineTaxAmount tax))
                ]
