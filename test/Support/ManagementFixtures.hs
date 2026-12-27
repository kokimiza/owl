{- | 管理会計の読み取りモデル・画面のテスト用に、イベントから帳簿状態を組む。

科目（集約の根と転記可能な子）・部門・予算・配賦規則・仕訳を
最小限のイベント列で作り、'Domain.Book.applyEvent' で再生する。
-}
module Support.ManagementFixtures
    ( stateOf
    , accountEvents
    , departmentEvent
    , budgetEvent
    , allocationEvent
    , postedEntryEvents
    , draftEntryEvents
    , entryEventsWithOrigin
    , postedEntryEventsDetailed
    , counterpartyEvent
    , clearingEvent
    , period
    , forecastKept
    , forecastKeptOn
    )
where

import Data.Either (fromRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, applyEvent, emptyBookState)
import Domain.Book.Account
    ( AccountCommand (..)
    , AccountId
    , AccountType
    , AccountUsage (..)
    , NewAccount (..)
    , Side
    )
import Domain.Clearing
    ( AllocationInput (..)
    , ClearingEvent (..)
    , ClearingId
    , ClearingInput (..)
    , createClearing
    )
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry
    ( DraftInput (..)
    , EntryId
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Management
    ( AllocationVersion
    , BudgetCellKey
    , BudgetEdition (..)
    , DepartmentInput (..)
    , ManagementEvent (..)
    )
import Domain.Management.Tags
    ( AllocationId
    , BudgetId
    , DepartmentId
    , LineTags
    , PeriodKey
    , mkPeriodKey
    )
import Domain.Master.Counterparty
    ( CounterpartyEvent (..)
    , CounterpartyId
    , CounterpartyInput (..)
    , CounterpartyRole (..)
    )
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Query.ManagementView
    ( ForecastReport
    , ForecastSetting
    , ManagementSelection
    , forecastReport
    , forecastReportOn
    )
import Support.Fixtures (assured, mkId, pos, reason)

import Domain.Book.Account qualified as Account


stateOf :: [DomainEvent] -> BookState
stateOf = foldl' applyEvent emptyBookState


period :: Integer -> Int -> PeriodKey
period year month = assured (mkPeriodKey year month)


{- | 転記可能な科目を作るイベント（根の集約科目と子）。根の科目コードは、子のコードの末尾を除いたもの。
子の識別子は @mkId n@、根は @mkId (900000 + n)@。
-}
accountEvents :: Int -> Text -> Text -> AccountType -> Bool -> [DomainEvent]
accountEvents n code name accountType openItem =
    [ AccountEvent event
    | event <-
        fromRight
            (error "fixture account root")
            ( Account.decide
                usage
                ( AddAccount
                    rootId
                    (NewAccount (T.dropEnd 1 code) name Nothing (Just accountType) False False False False)
                )
                Account.emptyChart
            )
            : fromRight
                (error "fixture account")
                ( Account.decide
                    usage
                    ( AddAccount
                        (mkId n)
                        (NewAccount code name (Just rootId) Nothing True False openItem False)
                    )
                    chartAfterRoot
                )
            : []
    ]
    where
        rootId = mkId (900000 + n)
        usage = const (AccountUsage True False)
        chartAfterRoot =
            case Account.decide
                usage
                ( AddAccount
                    rootId
                    (NewAccount (T.dropEnd 1 code) name Nothing (Just accountType) False False False False)
                )
                Account.emptyChart of
                Right event -> Account.applyEvent Account.emptyChart event
                Left _ -> Account.emptyChart


departmentEvent :: DepartmentId -> Text -> Text -> DomainEvent
departmentEvent i code name =
    ManagementEvent
        ( DepartmentRegistered
            i
            (DepartmentInput code name (fromGregorian 2026 1 1))
        )


budgetEvent :: BudgetId -> Text -> [(BudgetCellKey, Integer)] -> DomainEvent
budgetEvent i label cells =
    ManagementEvent
        ( BudgetEditionRecorded
            i
            (FiscalYearId "FY2026")
            ( BudgetEdition
                label
                (reason "年度計画")
                (Map.fromList [(cell, Money JPY amount) | (cell, amount) <- cells])
            )
        )


allocationEvent :: AllocationId -> AllocationVersion -> DomainEvent
allocationEvent i version =
    ManagementEvent (AllocationVersionAdopted i version)


postedEntryEvents
    :: Int -> Day -> Text -> [(AccountId, Side, Integer, LineTags)] -> [DomainEvent]
postedEntryEvents n day description specs =
    entryEventsWithOrigin n day description (Manual (reason "test")) True specs


draftEntryEvents
    :: Int -> Day -> Text -> [(AccountId, Side, Integer, LineTags)] -> [DomainEvent]
draftEntryEvents n day description specs =
    entryEventsWithOrigin n day description (Manual (reason "test")) False specs


entryEventsWithOrigin
    :: Int
    -> Day
    -> Text
    -> Origin
    -> Bool
    -> [(AccountId, Side, Integer, LineTags)]
    -> [DomainEvent]
entryEventsWithOrigin n day description origin post specs =
    JournalEvent (JournalDrafted entry)
        : [JournalEvent (JournalPosted entryId' mempty) | post]
    where
        entryId' :: EntryId
        entryId' = mkId n
        entry =
            fromRight (error "fixture entry") $
                createDraftEntry
                    entryId'
                    DraftInput {
                        diKind = Regular
                        , diDate = day
                        , diDescription = description
                        , diLines =
                            [ LineInput account Nothing side (pos amount) Nothing Nothing Nothing Nothing tags
                            | (account, side, amount, tags) <- specs
                            ]
                        , diOrigin = origin
                        , diPostingKey = Nothing
                        , diReversal = Nothing
                        }


-- | 取引先を登録するイベント。
counterpartyEvent :: CounterpartyId -> Text -> DomainEvent
counterpartyEvent i name =
    CounterpartyEvent
        ( CounterpartyRegistered
            i
            (CounterpartyInput name Nothing Nothing Nothing Nothing (Customer :| []))
        )


{- | 取引先と支払期日を持つ確定仕訳。
明細は（科目・貸借・金額・割当・取引先・期日）。
-}
postedEntryEventsDetailed
    :: Int
    -> Day
    -> Text
    -> [(AccountId, Side, Integer, LineTags, Maybe CounterpartyId, Maybe Day)]
    -> [DomainEvent]
postedEntryEventsDetailed n day description specs =
    [JournalEvent (JournalDrafted entry), JournalEvent (JournalPosted entryId' mempty)]
    where
        entryId' :: EntryId
        entryId' = mkId n
        entry =
            fromRight (error "fixture entry") $
                createDraftEntry
                    entryId'
                    DraftInput {
                        diKind = Regular
                        , diDate = day
                        , diDescription = description
                        , diLines =
                            [ LineInput
                                account
                                Nothing
                                side
                                (pos amount)
                                counterparty
                                dueDate
                                Nothing
                                Nothing
                                tags
                            | (account, side, amount, tags, counterparty, dueDate) <- specs
                            ]
                        , diOrigin = Manual (reason "test")
                        , diPostingKey = Nothing
                        , diReversal = Nothing
                        }


{- | 消込を記録するイベント。充当は
（発生仕訳番号・発生明細・解消仕訳番号・解消明細・金額）。
仕訳番号は 'postedEntryEvents' の @n@ と同じ約束（@mkId n@）。
-}
clearingEvent
    :: Int -> AccountId -> Day -> [(Int, Int, Int, Int, Integer)] -> DomainEvent
clearingEvent n account appliedOn allocations =
    ClearingEvent
        $ ClearingRecorded
        $ fromRight (error "fixture clearing")
        $ createClearing
            (mkId n :: ClearingId)
            Nothing
            ClearingInput {
                ciAccount = account
                , ciAppliedOn = appliedOn
                , ciAllocations =
                    [ AllocationInput
                        (LineId (mkId originationEntry) originationLine)
                        (LineId (mkId resolutionEntry) resolutionLine)
                        (pos amount)
                    | ( originationEntry
                        , originationLine
                        , resolutionEntry
                        , resolutionLine
                        , amount
                        ) <-
                        allocations
                    ]
                , ciMemo = Nothing
                }


-- | すべてがその会計日のうちに記録されていた帳簿の予測（記録の遅れを問わないテスト用）。
forecastKept :: Day -> ManagementSelection -> BookState -> ForecastReport
forecastKept today selection state = forecastReport today selection (const (Just state)) state


forecastKeptOn :: ForecastSetting -> Day -> ManagementSelection -> BookState -> ForecastReport
forecastKeptOn setting origin selection state =
    forecastReportOn setting origin selection (const (Just state)) state
