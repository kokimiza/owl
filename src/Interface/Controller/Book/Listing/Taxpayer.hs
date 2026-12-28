-- | 納税者・税務判定・会計期間・科目の照会（設計書 11.2）。
module Interface.Controller.Book.Listing.Taxpayer
    ( taxAssessmentList
    , taxAssessmentOf
    , taxReturnList
    , closingCheck
    )
where

import Data.Text (Text)
import Data.Time.LocalTime (zonedTimeToUTC)

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Tax (taxAssessmentId)
import Infrastructure.OpenBook
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Book.Listing
import Interface.Presenter.Tax.Assessment (presentTaxAssessment, presentTaxAssessments)
import Interface.Presenter.Tax.Return (presentTaxReturns)
import Query.TaxAssessmentView (TaxAssessmentView (viewAssessment), taxAssessmentViews)
import Query.TaxReturnView (taxReturnViews)


-- | 税務判定の一覧。
taxAssessmentList :: Inquiry -> [Text]
taxAssessmentList inquiry =
    presentTaxAssessments lang state (taxAssessmentViews (openedTxHistory book) state)
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry


-- | 申告の記録の一覧。
taxReturnList :: Inquiry -> [Text]
taxReturnList inquiry =
    presentTaxReturns
        (inquiryLanguage inquiry)
        state
        (taxReturnViews (openedTxHistory (inquiryBook inquiry)) state)
    where
        state = inquiryState inquiry


-- | 一つの税務判定と根拠。
taxAssessmentOf :: Inquiry -> Text -> Either [Text] [Text]
taxAssessmentOf inquiry wanted = do
    i <- named inquiry (resolveTaxAssessment (bookTax state) wanted)
    Right $
        concat
            [ presentTaxAssessment lang state v
            | v <- taxAssessmentViews (openedTxHistory book) state
            , taxAssessmentId (viewAssessment v) == i
            ]
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry


-- | 締めの検証の結果（帳簿を変えない）。
closingCheck :: Inquiry -> Either Text Text -> Either [Text] [Text]
closingCheck inquiry wanted = do
    range <- periodNamed inquiry (either id id wanted)
    Right
        ( presentClosingCheck
            lang
            state
            (readiness emptyCheckInputs {checkedAt = Just (zonedTimeToUTC (inquiryNow inquiry))} range state)
        )
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry
