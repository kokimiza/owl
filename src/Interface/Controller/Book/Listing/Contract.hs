-- | 返済予定と期間配分の照会（設計書 11.2、FR-SCH-006）。
module Interface.Controller.Book.Listing.Contract
    ( loanSchedules
    , loanSchedule
    , loanDocument
    , apportionments
    , apportionmentOf
    , apportionmentFile
    )
where

import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Contract (contractContent, contractCounterparty, contractId)
import Domain.Contract.Apportionment (apportionmentNumber)
import Infrastructure.OpenBook
import Interface.Cli.Listing
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Contract.Apportionment
    ( apportionmentDocument
    , apportionmentNote
    , presentApportionment
    , presentApportionmentCandidates
    , presentApportionments
    , presentSeveral
    )
import Interface.Presenter.Contract.Schedule
import Query.ApportionmentView (ApportionmentView (..), apportionmentViews, matchingApportionments)
import Query.Export (ExportDocument)
import Query.ScheduleView (ScheduleView, matchingSchedules, scheduleViews, viewContract)


-- | 契約ごとの次の返済。
loanSchedules :: Inquiry -> Maybe Day -> Maybe Text -> Either [Text] [Text]
loanSchedules inquiry asOf wanted = do
    counterparty <- traverse (counterpartyNamed inquiry) wanted
    Right . presentScheduleList lang state (fromMaybe (inquiryDay inquiry) asOf) $
        [ view
        | view <- scheduleViews (inquiryDay inquiry) asOf (openedTxHistory book) state
        , maybe True ((`elem` contractCounterparty (contractContent (viewContract view)))) counterparty
        ]
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry


-- | 一つの契約の全回と根拠。
loanSchedule :: Inquiry -> Text -> Maybe Day -> ScheduleDetail -> Either [Text] [Text]
loanSchedule inquiry wanted asOf detail = do
    view <- loanWanted inquiry wanted asOf
    case detail of
        OnePayment one -> presentPayments lang state (inquiryTransactions inquiry) view one
        WholeSchedule -> Right (presentWholeSchedule lang state (inquiryTransactions inquiry) view)
        ComparedSchedule -> Right (presentComparison lang state (inquiryTransactions inquiry) view)
        _ -> Right (presentComingPayments lang state (inquiryTransactions inquiry) view)
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 返済予定を書き出す文書と、添える注意。
loanDocument :: Inquiry -> Text -> Maybe Day -> Either [Text] (ExportDocument, [Text])
loanDocument inquiry wanted asOf = do
    view <- loanWanted inquiry wanted asOf
    document <- first pure (scheduleDocument lang (inquiryState inquiry) view)
    pure (document, scheduleNotes lang view)
    where
        lang = inquiryLanguage inquiry


-- | 前払・前受の期間配分の一覧。
apportionments :: Inquiry -> Maybe Day -> Maybe Text -> Either [Text] [Text]
apportionments inquiry asOf wanted = do
    counterparty <- traverse (counterpartyNamed inquiry) wanted
    Right . presentApportionments lang state (fromMaybe (inquiryDay inquiry) asOf) $
        [ view
        | view <- apportionmentViews (inquiryDay inquiry) asOf (openedTxHistory book) state
        , maybe
            True
            (`elem` contractCounterparty (contractContent (apportionedContract view)))
            counterparty
        ]
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry


-- | 一つの契約の期間配分。
apportionmentOf :: Inquiry -> Text -> Maybe Int -> Maybe Day -> Either [Text] [Text]
apportionmentOf inquiry wanted chosen asOf =
    apportionmentWanted inquiry wanted chosen asOf <&> \case
        [view] -> presentApportionment lang state (inquiryTransactions inquiry) view
        several -> presentSeveral lang state several
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 期間配分を書き出す文書と、添える注意。
apportionmentFile
    :: Inquiry -> Text -> Maybe Int -> Maybe Day -> Either [Text] (ExportDocument, [Text])
apportionmentFile inquiry wanted chosen asOf = do
    views <- apportionmentWanted inquiry wanted chosen asOf
    pure (apportionmentDocument lang (inquiryState inquiry) views, [apportionmentNote lang])
    where
        lang = inquiryLanguage inquiry


{- | 語が指す契約の期間配分。番号を省けば、その契約のものすべて。
契約が一つに決まらなければ、選ばずに候補を示す。
-}
apportionmentWanted
    :: Inquiry -> Text -> Maybe Int -> Maybe Day -> Either [Text] [ApportionmentView]
apportionmentWanted inquiry wanted chosen asOf = case found of
    first' : rest
        | all ((== contractOf first') . contractOf) rest
        , numbered@(_ : _) <- filter isChosen found ->
            Right numbered
        | all ((== contractOf first') . contractOf) rest -> Left (candidates [])
    several -> Left (candidates several)
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry
        views = apportionmentViews (inquiryDay inquiry) asOf (openedTxHistory book) state
        contractOf = contractId . apportionedContract
        isChosen view = all (== apportionmentNumber (apportionmentAsOf view)) chosen
        candidates = presentApportionmentCandidates lang state wanted
        found = case resolveContract (bookContracts state) wanted of
            Right i -> filter ((== i) . contractOf) views
            Left _ -> matchingApportionments wanted views


{- | 語が指す契約の予定。ID で引けなければ、題名と取引先の名前から探す。
一つに決まらなければ、選ばずに候補を示す。
-}
loanWanted :: Inquiry -> Text -> Maybe Day -> Either [Text] ScheduleView
loanWanted inquiry wanted asOf = case chosen of
    [view] -> Right view
    several -> Left (presentCandidates lang state wanted several)
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry
        views = scheduleViews (inquiryDay inquiry) asOf (openedTxHistory book) state
        chosen = case resolveContract (bookContracts state) wanted of
            Right i -> filter ((== i) . contractId . viewContract) views
            Left _ -> matchingSchedules wanted views
