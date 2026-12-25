-- | 記録を読むコマンドの共通の足場（設計書 11.2）：開いた帳簿と今の時刻から、語を解決し、失敗を利用者の言葉にする。
module Interface.Controller.Book.Listing.Common
    ( Inquiry (..)
    , inquiryState
    , inquiryDay
    , inquiryTransactions
    , named
    , failing
    , traced
    , projectionOf
    , recorded
    , periodNamed
    , accountNamed
    , counterpartyNamed
    )
where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (ZonedTime, localDay, zonedTimeToLocalTime, zonedTimeZone)

import Application.Command.Error (AppError (InvalidRequest))
import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Account (AccountId)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Period.FiscalYear (findNamedRange)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id (Id, Kind (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Language (Language)
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.History.Diff (presentDiffError)
import Interface.Presenter.History.Log (presentReferenceError)
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Traceability.Explain
import Query.Diff (DiffError (DiffHistory))
import Query.History (asRecordedAt)
import Query.Reference (resolveReference)
import Query.Traceability


-- | 照会に使うもの：表示の言語・今の時刻・開いた帳簿。
data Inquiry = Inquiry {
    inquiryLanguage :: Language
    , inquiryNow :: ZonedTime
    , inquiryBook :: OpenBook
    }


inquiryState :: Inquiry -> BookState
inquiryState = openedState . inquiryBook


inquiryDay :: Inquiry -> Day
inquiryDay = localDay . zonedTimeToLocalTime . inquiryNow


inquiryTransactions :: Inquiry -> [Id 'KTx]
inquiryTransactions = bookTransactionIds . inquiryState


-- | 解決できなかった語を、原因と直し方の行にする。
named :: Inquiry -> Either [RequestError] a -> Either [Text] a
named inquiry =
    first
        (noticeLines . presentFailure lang (labelsFor (inquiryState inquiry)) . Refused . InvalidRequest)
    where
        lang = inquiryLanguage inquiry


failing :: Inquiry -> ListingText -> Either [Text] a
failing inquiry text = Left [listingText (inquiryLanguage inquiry) text]


traced :: Inquiry -> Either TraceError a -> Either [Text] a
traced inquiry = first (pure . presentTraceError (inquiryLanguage inquiry) (inquiryState inquiry))


projectionOf :: Inquiry -> Either [Text] TraceProjection
projectionOf inquiry = traced inquiry (projectTrace (openedTxHistory (inquiryBook inquiry)))


-- | 記録軸の時点の帳簿。省略すれば今の記録。
recorded :: Inquiry -> Maybe Text -> Either [Text] BookState
recorded inquiry = maybe (Right (inquiryState inquiry)) \reference -> do
    point <-
        first
            (pure . presentReferenceError lang known)
            (resolveReference (zonedTimeZone (inquiryNow inquiry)) history reference)
    first (pure . presentDiffError lang known . DiffHistory) (asRecordedAt point history)
    where
        lang = inquiryLanguage inquiry
        known = inquiryTransactions inquiry
        history = openedTxHistory (inquiryBook inquiry)


periodNamed :: Inquiry -> Text -> Either [Text] DateRange
periodNamed inquiry name =
    maybe
        (failing inquiry (UnknownPeriod name))
        Right
        (findNamedRange name (bookYears (inquiryState inquiry)))


accountNamed :: Inquiry -> Text -> Either [Text] AccountId
accountNamed inquiry = named inquiry . resolveAccountAny (inquiryState inquiry)


counterpartyNamed :: Inquiry -> Text -> Either [Text] CounterpartyId
counterpartyNamed inquiry = named inquiry . resolveCounterparty (bookCounterparties (inquiryState inquiry))
