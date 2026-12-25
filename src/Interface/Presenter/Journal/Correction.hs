{- | プレゼンター：訂正の仕訳が、締めた期間をどう直したか（FR-COR-013、設計書 6.17.6 K11）。
状態は、その仕訳を記録した時点のものを受け取る。
-}
module Interface.Presenter.Journal.Correction
    ( presentCorrectionTiming
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Reference (displayCloseIn)
import Domain.Book (BookState, bookClosings)
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.Correction
import Interface.Catalog.Language (Language)
import Query.CorrectionView (CorrectionTiming (..))


presentCorrectionTiming :: Language -> BookState -> CorrectionTiming -> Text
presentCorrectionTiming lang state =
    correctionText lang . \case
        InOpenPeriod -> OpenPeriodText
        PriorPeriodCorrection (PeriodId period) -> LaterPeriodText period
        ReopenedCorrection close why ->
            AfterReopeningText (displayCloseIn (bookClosings state) close) (reasonToText why)
