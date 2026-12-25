-- | マスタ・科目・補助科目・期間
module Interface.Presenter.Book.Listing.Master
    ( presentMasterTable
    , presentAccounts
    , presentSubaccounts
    , presentSubaccountBalances
    , presentPeriods
    )
where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book
import Domain.Book.Account
    ( AccountId
    , AccountType
    , findSubaccount
    , subaccountCode
    , subaccountName
    , subaccountStatus
    )
import Domain.Book.Context (findBookPeriod)
import Domain.Period.FiscalYear
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Master.MasterList
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain
import Query.MasterView (chartViewWithBalances, sectionElement, sectionRows)
import Query.SubaccountBalanceView
    ( SubaccountBalance (balanceSubaccount)
    , SubaccountBalanceView (..)
    , subaccountBalanceView
    )
import Query.Traceability

import Domain.Book.Account qualified as Account
import Query.MasterView qualified as MasterView
import Query.SubaccountBalanceView qualified as Split


-- マスタ・科目・期間 ---------------------------------------------------------

-- | マスタの表。先頭の列に、ほかのコマンドの引数に使える短縮 ID を置く。
presentMasterTable :: Language -> Day -> MasterTab -> BookState -> [Text]
presentMasterTable lang today tab state =
    tableOf
        lang
        (say lang IdColumn : masterHeader screen)
        [fromMaybe mempty (itemKey item) : cells | ItemRow item cells <- masterRows screen]
    where
        screen = presentMaster lang today tab state


-- | 科目の表（会計要素・親子・コードの順、FR-MST-006）。字下げが階層を示す。
presentAccounts :: Language -> Day -> Maybe AccountType -> BookState -> [Text]
presentAccounts lang today element state =
    tableOf
        lang
        (masterHeader screen)
        [ cells
        | ItemRow (AccountItem row) cells <- masterRows screen
        , maybe
            True
            (const (MasterView.chartCode row `elem` wanted || MasterView.chartOwner row `elem` map Just wanted))
            element
        ]
    where
        screen = presentMaster lang today AccountsTab state
        wanted =
            [ MasterView.chartCode row
            | sec <- chartViewWithBalances today state
            , Just (sectionElement sec) == element
            , row <- sectionRows sec
            ]


presentSubaccounts :: Language -> Day -> BookState -> AccountId -> [Text]
presentSubaccounts lang today state account =
    table
        lang
        [IdColumn, CodeColumn, NameColumn, BalanceColumn, StatusColumn]
        [ [ displayNode state (EntityNode (RefSubaccount i))
          , subaccountCode sub
          , subaccountName sub
          , groupDigits (Split.balanceAmount r)
          , statusWord lang case subaccountStatus sub of
                Account.Active -> NodeActive
                Account.Inactive reason -> NodeInactive reason
          ]
        | r <- balanceRows (subaccountBalanceView (bookChart state) (bookLedger state) account today)
        , Just i <- [balanceSubaccount r]
        , Just sub <- [findSubaccount account i (bookChart state)]
        ]


-- | 補助科目ごとの残高と、科目全体の残高（借方を正とする）。
presentSubaccountBalances :: Language -> BookState -> SubaccountBalanceView -> [Text]
presentSubaccountBalances lang state v =
    say lang (AsOfNote (T.show (balanceAsOf v)))
        : renderTable
            (map (say lang) [SubaccountColumn, BalanceColumn])
            ( [ [maybe (say lang NoSubaccount) named (balanceSubaccount r), groupDigits (Split.balanceAmount r)]
              | r <- balanceRows v
              ]
                <> [[say lang TotalRow, groupDigits (balanceAccountTotal v)]]
            )
    where
        named i =
            maybe
                (displayNode state (EntityNode (RefSubaccount i)))
                (\s -> T.concat [subaccountCode s, nameSeparator, subaccountName s])
                (findSubaccount (balanceAccount v) i (bookChart state))


presentPeriods :: Language -> BookState -> [Text]
presentPeriods lang state =
    table
        lang
        [YearColumn, PeriodColumn, FromColumn, ToColumn, StatusColumn]
        [ [y, p, T.show (periodStart period), T.show (periodEnd period), status (periodStart period)]
        | year <- fiscalYears (bookYears state)
        , let
            FiscalYearId y = fiscalYearId year
        , period <- toList (periods year)
        , let
            PeriodId p = periodId period
        ]
    where
        status start = say lang case findBookPeriod state start of
            InPeriod _ Open -> OpenPeriod
            InPeriod _ Closed -> ClosedPeriod
            NoFiscalYear -> NoValue
