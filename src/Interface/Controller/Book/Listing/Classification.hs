-- | 分析軸と部門の照会（設計書 11.2、FR-MGT-001・002）。
module Interface.Controller.Book.Listing.Classification
    ( dimensionList
    , dimensionTotals
    , departmentTree
    , departmentTotals
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Input (AxisRequest, resolveAxis)
import Application.Port.Resolve.Reference (resolveAccountAny)
import Application.Port.Resolve.Value (resolveDateRange)
import Domain.Book
import Domain.Ledger.JournalEntry (accountingDate, findPostedEntries)
import Domain.Shared.DateRange (DateRange)
import Interface.Cli.Listing (DepartmentBreakdown (..), TotalsQuery (..))
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Management.Classification
import Query.DimensionView


dimensionList :: Inquiry -> [Text]
dimensionList inquiry = presentDimensions (inquiryLanguage inquiry) (inquiryState inquiry)


departmentTree :: Inquiry -> Maybe Day -> [Text]
departmentTree inquiry asOf =
    presentDepartments
        (inquiryLanguage inquiry)
        (inquiryState inquiry)
        (fromMaybe (inquiryDay inquiry) asOf)


dimensionTotals :: Inquiry -> AxisRequest -> TotalsQuery -> Either [Text] [Text]
dimensionTotals inquiry wanted query = do
    state <- recorded inquiry (totalsAt query)
    axis <- named inquiry (resolveAxis state wanted)
    account <- named inquiry (resolveAccountAny state (totalsAccount query))
    range <- named inquiry (rangeOf inquiry query state)
    pure $
        presentDimensionTotals
            (inquiryLanguage inquiry)
            state
            account
            range
            (dimensionViewForAccount (bookManagement state) (bookLedger state) range axis account)


departmentTotals :: Inquiry -> DepartmentBreakdown -> TotalsQuery -> Either [Text] [Text]
departmentTotals inquiry breakdown query = do
    state <- recorded inquiry (totalsAt query)
    account <- named inquiry (resolveAccountAny state (totalsAccount query))
    range <- named inquiry (rangeOf inquiry query state)
    let
        lang = inquiryLanguage inquiry
    pure $ case breakdown of
        ByHierarchy restated ->
            presentDepartmentTotals lang state account range $
                departmentRollupView
                    (bookManagement state)
                    (bookLedger state)
                    range
                    (maybe HierarchyAsOfDate HierarchyRestated restated)
                    account
        ByOfficeAndDepartment ->
            presentOfficeDepartmentTotals lang state account range $
                officeDepartmentView (bookManagement state) (bookLedger state) range account


-- | 省けば、最初の仕訳の日から今日まで。
rangeOf :: Inquiry -> TotalsQuery -> BookState -> Either [RequestError] DateRange
rangeOf inquiry query state = resolveDateRange start end
    where
        end = fromMaybe (inquiryDay inquiry) (totalsTo query)
        start =
            fromMaybe
                (minimum (end : map accountingDate (findPostedEntries (bookLedger state))))
                (totalsFrom query)
