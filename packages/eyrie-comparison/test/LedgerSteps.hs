-- | 仕訳・消込・締めの記録を、並べ方を変えて試すための帳簿と操作（FR-EYR-118）。
module LedgerSteps
    ( ledgerBook
    , ledgerCommands
    , hasClose
    , hasClearing
    , posted
    , entry
    , positive
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Domain.Book
import Domain.Book.Account (AccountCommand (..), NewAccount (..))
import Domain.Book.State (recordTransaction)
import Domain.Book.Step hiding (Standpoint (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (DraftInput (..), EntryId, EntryKind (..), LineInput (..), Origin (..))
import Domain.Management.Tags (Axis (..), AxisRequirement (..), emptyLineTags)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Currency (..), Money (..), Positive, mkPositive)
import Domain.Shared.Reason (Reason, mkReason)
import Eyrie (CommitId)
import Eyrie.Testing.Scenario (sampleId)
import Test.QuickCheck hiding (Positive)

import Domain.Book.Account qualified as Account
import Domain.Book.Step qualified as Owl
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Correction qualified as Correction
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Office qualified as Office
import Domain.Period.FiscalYear qualified as Period

import Steps


-- | 未払金と、その支払がある帳簿。会計年度は 2 か月だけにして、年度の締めまで届くようにする。
ledgerBook :: Either String (Judged CommitId)
ledgerBook = do
    base <- newBook
    reason <- maybe (Left "reason") Right (either (const Nothing) Just (mkReason "理由一"))
    amount <- maybe (Left "amount") Right (positive 1000)
    office <-
        first
            show
            ( decide
                ( WriteOffice
                    ( Office.RegisterOffice
                        (i' 31)
                        (Office.OfficeInput "本店" (Office.OfficeAddress Nothing ("千代田1-1" :| [])) (fromGregorian 2026 11 1))
                    )
                )
                (judgedBook base)
            )
    foldM
        put
        -- 拠点の登録はまだ判断できないので、検証せずに反映する
        base {judgedBook = foldl' applyEvent (recordTransaction genesis (judgedBook base)) office}
        [
            [ WriteAccount
                (AddAccount (i' 8) (NewAccount "2" "負債" Nothing (Just Account.Liability) False False False False))
            ]
        ,
            [ WriteAccount
                (AddAccount (i' 9) (NewAccount "2101" "未払金" (Just (i' 8)) Nothing True False True False))
            ]
        , [WritePeriod (Period.AddFiscalYear (fromGregorian 2026 11 1) (fromGregorian 2026 12 31))]
        , posted (i' 20) (entry reason (fromGregorian 2026 11 5) 7 9 amount)
        , posted (i' 21) (entry reason (fromGregorian 2026 11 6) 9 5 amount)
        ]
    where
        put judged commands' = foldM one judged commands'
        one judged command = do
            events <- first show (decide command (judgedBook judged))
            first show (Owl.step (Owl.Standpoint (sampleId 0) (const True) Nothing) events judged)


-- | 報告は基準の記録を指すので、最初の記録があることにする。
genesis :: TxHeader
genesis = TxHeader (i' 0) (i' 30) Genesis (declaredUser "試験") (UTCTime (fromGregorian 2026 11 1) 0)


posted :: EntryId -> DraftInput -> [BookCommand]
posted i input = [WriteJournal (Journal.CreateDraft i input), WriteJournal (Journal.Post i [])]


entry :: Reason -> Day -> Word -> Word -> Positive -> DraftInput
entry reason date debit credit amount =
    DraftInput {
        diKind = Regular
        , diDate = date
        , diDescription = "取引"
        , diLines = [line Account.Debit debit, line Account.Credit credit]
        , diOrigin = Manual reason
        , diPostingKey = Nothing
        , diReversal = Nothing
        }
    where
        line side n = LineInput (i' (fromIntegral n)) Nothing side amount Nothing Nothing Nothing Nothing emptyLineTags


positive :: Integer -> Maybe Positive
positive n = either (const Nothing) Just (mkPositive (Money JPY n))


-- | 同じ対象に当たりやすいよう、日付・金額・理由の選択肢を少なくする。
ledgerCommands :: CommitId -> BookState -> Gen [BookCommand]
ledgerCommands name state =
    frequency
        [ (3, posted new <$> input)
        , (2, (\d -> [WriteJournal (Journal.CreateDraft new d)]) <$> input)
        ,
            ( 2
            , ( \d r ->
                    [ WriteJournal
                        ( Journal.CreateDraft
                            new
                            d {diKind = Opening, diDate = fromGregorian 2026 11 1, diOrigin = OpeningBalance r}
                        )
                    , WriteJournal (Journal.Post new [])
                    ]
              )
                <$> input
                <*> why
            )
        ,
            ( 3
            , (\i d text -> [WriteJournal (Journal.EditHeader i d text)])
                <$> entryId'
                <*> date
                <*> elements ["甲", "乙"]
            )
        , (3, (\i -> [WriteJournal (Journal.Post i [])]) <$> entryId')
        , (2, (\i -> [WriteJournal (Journal.DiscardDraft i)]) <$> entryId')
        , (3, (\i d r -> [WriteJournal (Journal.Reverse i new d r)]) <$> entryId' <*> date <*> why)
        ,
            ( 2
            , (\i d r -> [CorrectJournal (Correction.ReverseWithClearings i new d r)])
                <$> entryId'
                <*> date
                <*> why
            )
        , (2, (\a b r -> [WriteJournal (Journal.Distinguish [a, b] r)]) <$> entryId' <*> entryId' <*> why)
        , (6, (\c -> [WriteClearing (Clearing.RecordClearing (fresh name) c)]) <$> clearing)
        , (3, (\i r -> [WriteClearing (Clearing.CancelClearing i r)]) <$> clearingId' <*> why)
        ,
            ( 3
            , (\i c r -> [WriteClearing (Clearing.CorrectClearing i (fresh name) c r)])
                <$> clearingId'
                <*> clearing
                <*> why
            )
        , (6, elements [close "2026-11", close "2026-12", closeYear])
        , (3, (\i r -> [WriteClosing emptyCheckInputs (Closing.ReopenClose i r)]) <$> closeId' <*> why)
        , (1, (\r -> [WriteAccount (DeactivateAccount (i' 6) r)]) <$> why)
        ,
            ( 1
            , (\a r -> [WriteAccount (SetAxisRequirement (i' 5) DepartmentAxis a r)])
                <$> elements [AxisRequired, AxisOptional]
                <*> why
            )
        , (1, (\t r -> [WriteAccount (RenameAccount (i' 5) t t r)]) <$> elements ["1101", "9009"] <*> why)
        , (1, pure [WritePeriod (Period.AddFiscalYear (fromGregorian 2026 10 1) (fromGregorian 2026 10 31))])
        ]
    where
        new = fresh name
        date = elements [fromGregorian 2026 11 20, fromGregorian 2026 12 5, fromGregorian 2027 1 5]
        amount = elements (mapMaybe positive [300, 1000])
        input = (\r d (a, b) -> entry r d a b) <$> why <*> date <*> elements [(5, 6), (7, 9), (9, 5)] <*> amount
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        entryId' = elements (i' 20 : i' 21 : Journal.findAllEntryIds (bookLedger state))
        clearing =
            ( \d a m ->
                Clearing.ClearingInput (i' 9) d [Clearing.AllocationInput (LineId (i' 20) 2) (LineId (i' 21) 1) a] m
            )
                <$> date
                <*> amount
                <*> elements [Nothing, Just "メモ"]
        clearingId' = elements (new' : Clearing.findAllClearingIds (bookClearing state))
        new' = fresh name
        closeId' = elements (fresh name : map Closing.closeId (Closing.allCloses (bookClosings state)))
        close month =
            [ WriteClosing
                emptyCheckInputs
                (Closing.ClosePeriod (fresh name) (Period.PeriodId month) reports (acks month))
            ]
        closeYear =
            [ WriteClosing
                emptyCheckInputs
                (Closing.CloseYear (fresh name) (Period.FiscalYearId "FY2026-11") reports (acks "FY2026-11"))
            ]
        reports = Closing.CloseReportIds (numbered 1 name) (numbered 2 name) (numbered 3 name)
        acks range =
            [ Closing.Ack (checkId found) r
            | coverage <- maybeToList (Period.findNamedRange range (bookYears state))
            , found <- readiness emptyCheckInputs coverage state
            , requiresAcknowledgement (checkStatus found)
            , Right r <- [mkReason "確認済み"]
            ]


hasClose :: Map CommitId Written -> Bool
hasClose = any (any (\case ClosingEvent _ -> True; _ -> False) . wrote)


hasClearing :: Map CommitId Written -> Bool
hasClearing = any (any (\case ClearingEvent _ -> True; _ -> False) . wrote)
