-- | 全回の書き出し
module Interface.Presenter.Contract.Schedule.Document
    ( scheduleDocument
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn, displayEntryIn)
import Domain.Book.State (BookState, bookContracts, bookLedger)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule.Words
import Query.Export (ExportDocument (..), ExportFormat (..), ExportTable (..), ExportValue (..))
import Query.ScheduleView


-- | 全回を一行ずつの表にする。金額は桁区切りのない数、計算できなければその理由。
scheduleDocument :: Language -> BookState -> ScheduleView -> Either Text ExportDocument
scheduleDocument lang state view = case viewLines view of
    Left _ -> Left (sayBroken lang ident)
    Right planned ->
        Right
            ExportDocument {
                documentKind = scheduleDocumentKind
                , documentFormat = ExportCsv
                , documentTable = Just (ExportTable headers headers (map row planned))
                , documentJson = Nothing
                , documentText = Nothing
                , documentRows = Just (length planned)
                , documentOmissions = []
                }
    where
        ident = displayContractIn (bookContracts state) (contractId (viewContract view))
        headers =
            map
                ($ lang)
                [ sayColContract
                , sayColTitle
                , sayColLine
                , sayColDue
                , sayColMayMove
                , sayColPrincipal
                , sayColInterest
                , sayColPayment
                , sayColBalance
                , sayColBasis
                , sayColStatus
                , sayColPaidInterest
                , sayColPaidPrincipal
                , sayColEntries
                , sayColStatedBy
                , sayColPrincipalDifference
                , sayColInterestDifference
                ]
        row l =
            [ ValueText ident
            , ValueText (contractTitle (contractContent (viewContract view)))
            , ValueText (lineText lang (lineKey l))
            , ValueText (T.show (dueOn l))
            , ValueBool (dueUncertain l)
            , amount (principal l)
            , amount (interestAmount l)
            , amount (paymentOf l)
            , amount (remaining l)
            , ValueText (basisText lang (calculation l))
            , ValueText (paymentStatusText lang (paymentStatus view l))
            , paid Interest l
            , paid Principal l
            , ValueText
                ( T.unwords
                    [ displayEntryIn (bookLedger state) (settledBy (matchedSettlement m))
                    | m <- matchesOf view (lineKey l)
                    , matchedStanding m == MatchCounts
                    ]
                )
            , maybe (ValueText T.empty) (ValueInteger . toInteger . replacedBy) (computedFigure l)
            , difference principal computedPrincipal l
            , difference interestAmount computedInterest l
            ]
        difference theirs ours l =
            maybe
                (ValueText T.empty)
                (\c -> ValueInteger (minor (theirs l) - minor (ours c)))
                (computedFigure l)
        paid purpose l = ValueInteger (paidFor purpose view l)
        amount = ValueInteger . minor
