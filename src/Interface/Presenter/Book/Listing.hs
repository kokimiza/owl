{- | プレゼンター：記録を読むコマンドの表示（設計書 11.2・11.4）。

一覧は表と件数、一件の詳細は項目の一覧に続けて由来と関係（'presentEntityExplanation'）を示す。
法令に基づく判定には規則の版・出典・一次資料の確認日を必ず添える（設計書 11.5、6.19.3）。
-}
module Interface.Presenter.Book.Listing
    ( presentRecords
    , presentRecord
    , presentMasterTable
    , presentAccounts
    , presentSubaccounts
    , presentSubaccountBalances
    , presentPeriods
    , presentTaxpayer
    , presentTaxpayerHistory
    , presentOpenItems
    , presentObservations
    , presentMatches
    , presentReview
    , presentSchedule
    , presentStatement
    , presentJournalTable
    , presentLedgerTable
    , presentPreservation
    , presentPreservationDetail
    , presentRetention
    , presentRules
    , presentRule
    , presentLocations
    , presentStorage
    , presentKnownFacts
    , presentClosingCheck
    )
where

import Interface.Presenter.Book.Listing.Closing
import Interface.Presenter.Book.Listing.Finance
import Interface.Presenter.Book.Listing.LegalRule
import Interface.Presenter.Book.Listing.Master
import Interface.Presenter.Book.Listing.Pending
import Interface.Presenter.Book.Listing.Preservation
import Interface.Presenter.Book.Listing.Record
import Interface.Presenter.Book.Listing.Storage
import Interface.Presenter.Book.Listing.Taxpayer

