-- | 定期取引・期首の取崩し・償却の予定の照会（設計書 11.2）。
module Interface.Controller.Book.Listing.Planned
    ( recurringList
    , recurringOf
    , reversalList
    , depreciationSchedule
    , cashForecast
    )
where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (zonedTimeZone)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Context (managementContext)
import Domain.Management (findRecurring, recurringId)
import Domain.Shared.Occasion (Occasion (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Management.Budget (ManagementText (ForecastFutureOrigin), managementText)
import Interface.Cli.Listing (ForecastDetail (..))
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Book.Listing
import Interface.Presenter.Management.ForecastListing
import Interface.Presenter.Management.Recurring (presentRecurring, presentRecurringList)
import Interface.Presenter.Management.Reversal (presentReversals)
import Query.ManagementView
    ( ForecastSetting
    , defaultSelection
    , forecastReportOn
    , recordedOn
    )
import Query.RecurringView (recurringRecords, recurringView, rovRecurring)
import Query.ReversalView (reversalView)

import Domain.Asset qualified as Asset


-- | 定期取引の一覧と、処理していない回。
recurringList :: Inquiry -> Maybe Day -> Either [Text] [Text]
recurringList inquiry asOf =
    let
        reference = fromMaybe (inquiryDay inquiry) asOf
    in
        Right (presentRecurringList lang state reference (recurringAt reference))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry

        recurringAt day = recurringView day (managementContext Recording state) (bookManagement state) (bookEvidence state)


-- | 一つの定期取引の条件と回ごとの仕訳。
recurringOf :: Inquiry -> Text -> Maybe Day -> Either [Text] [Text]
recurringOf inquiry wanted asOf = do
    i <- named inquiry (resolveRecurring (bookManagement state) wanted)
    let
        reference = fromMaybe (inquiryDay inquiry) asOf
    Right $
        concat
            [ presentRecurring
                lang
                state
                (inquiryTransactions inquiry)
                reference
                (recurringRecords (openedTxHistory book) i)
                recurring
                [v | v <- recurringAt reference, recurringId (rovRecurring v) == i]
            | recurring <- toList (findRecurring i (bookManagement state))
            ]
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry

        recurringAt day = recurringView day (managementContext Recording state) (bookManagement state) (bookEvidence state)


-- | 期首の取崩しの予定。
reversalList :: Inquiry -> Maybe Day -> Either [Text] [Text]
reversalList inquiry asOf =
    let
        reference = fromMaybe (inquiryDay inquiry) asOf
    in
        Right . presentReversals lang state reference $
            reversalView reference (bookManagement state) (bookLedger state)
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 一つの資産の償却予定。
depreciationSchedule :: Inquiry -> Text -> Either [Text] [Text]
depreciationSchedule inquiry wanted = do
    i <- named inquiry (resolveResource (bookAssets state) wanted)
    case (Asset.findResource i (bookAssets state), Asset.findValuation i (bookAssets state)) of
        (Just resource, Just valuation) -> Right (presentSchedule lang state resource valuation)
        _ -> Right [listingText lang NoRows]
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 資金繰り予測。先の日の残高は記録にないので、基準の日は今日まで。
cashForecast :: Inquiry -> Maybe Day -> ForecastSetting -> ForecastDetail -> Either [Text] [Text]
cashForecast inquiry asOf setting detail
    | origin > inquiryDay inquiry = Left [managementText lang (ForecastFutureOrigin (T.show origin))]
    | otherwise =
        Right
            (present lang (forecastReportOn setting origin defaultSelection recordedBy (inquiryState inquiry)))
    where
        lang = inquiryLanguage inquiry
        origin = fromMaybe (inquiryDay inquiry) asOf
        recordedBy = recordedOn (zonedTimeZone (inquiryNow inquiry)) (openedTxHistory (inquiryBook inquiry))
        present = case detail of
            ForecastBalances -> presentForecastBalances
            ForecastValidity -> presentForecastValidity
            ForecastSettlement -> presentForecastSettlement
