-- | プレゼンター：申告の記録の一覧（FR-AMD-004、設計書 6.30）。取り下げた記録も、理由とともに示す。
module Interface.Presenter.Tax.Return (presentTaxReturns) where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayReportIn, displayTaxReturnIn)
import Domain.Book (BookState, bookReports, bookTaxReturns)
import Domain.Shared.Id (displayId)
import Domain.Shared.Reason (reasonToText)
import Domain.TaxReturn
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Tax.Return
import Interface.Presenter.Table (renderTable)
import Query.TaxReturnView (TaxReturnView (..))
import Query.Traceability (TxRef (txRefId))


presentTaxReturns :: Language -> BookState -> [TaxReturnView] -> [Text]
presentTaxReturns lang state = \case
    [] -> [say NoReturns]
    views ->
        renderTable
            ( map
                say
                [ IdColumn
                , TaxColumn
                , PeriodColumn
                , KindColumn
                , FiledOnColumn
                , ReportColumn
                , RecordedColumn
                , StatusColumn
                ]
            )
            (map row views)
            <> [say RecordNote]
    where
        say = returnText lang
        shown = displayTaxReturnIn (bookTaxReturns state)
        row v =
            [ shown (taxReturnIdOf r)
            , filedTaxText lang (returnTax input)
            , taxPeriodText (returnPeriod input)
            , say (kindText (returnKind input) (foldMap shown (returnAmends input)))
            , T.show (returnFiledOn input)
            , maybe (say NoReport) (displayReportIn (bookReports state)) (returnReport input)
            , maybe (say NoTx) (displayId . txRefId) (viewReturnRecordedIn v)
            , say (statusText (returnStatusOf r) (viewAmendedBy v))
            ]
            where
                r = viewReturn v
                input = taxReturnInputOf r
        kindText = \case
            InitialReturn -> const FirstReturn
            AmendedReturn -> AmendsReturn
            CorrectionByAuthority -> CorrectsReturn
        statusText status amendedBy = case status of
            WithdrawnReturn reason -> Withdrawn (reasonToText reason)
            StandingReturn
                | null amendedBy -> Standing
                | otherwise -> AmendedBy (T.intercalate (say ListSeparator) (map shown amendedBy))
