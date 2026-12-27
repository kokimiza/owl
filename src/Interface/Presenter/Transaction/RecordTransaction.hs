-- | プレゼンター：取引の記録の確認画面と応答（要件 7.1、UX-006）。
module Interface.Presenter.Transaction.RecordTransaction
    ( presentRecorded
    , presentTransactionConfirmation
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookState, bookLegalRules)
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (LineTax (..), taxAmountOf, taxRateOf)
import Domain.Tax.LineRateService (LineTaxInput (..), decideLineTax)
import Interface.Catalog.Contract.Schedule.Number (percentText)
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

-- | 記録する前の確認。税率は記録するときと同じ規則で選んで示す。決められなければそう示し、記録するときに理由を示して断る。
presentTransactionConfirmation :: Language -> BookState -> RecordTransactionRequest -> [Text]
presentTransactionConfirmation lang state request =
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
                [ taxAmountOf tax (tlAmount line)
                | line <- lines'
                , Just (Right tax) <- [taxOf line]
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
                        , taxText line <$> taxOf line
                        , T.show <$> tlDueDate line
                        , tlCounterparty line
                        , tlMemo line
                        ]
        taxOf line = decided line <$> tlTax line
        decided line tax =
            first (const tax) (decideLineTax (bookLegalRules state) (rtDate request) (tlAmount line) tax)
        taxText line = \case
            Left tax -> T.unwords [tokenOf taxTreatmentTokens (inputTreatment tax), confirmRateUndecidedText lang]
            Right tax ->
                T.unwords
                    [ tokenOf taxTreatmentTokens (lineTaxTreatment tax) <> foldMap percentText (taxRateOf tax)
                    , tokenOf taxInclusiveTokens (lineTaxInclusive tax)
                    , groupDigits (taxAmountOf tax (tlAmount line))
                    ]
