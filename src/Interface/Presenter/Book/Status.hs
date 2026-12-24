{- | 帳簿の状態の表示（@owl status@、FR-BOOK-005・UX-004〜UX-006、要件定義書 17.3）。

最初に帳簿・期間・未処理事項の件数を示し、件数のあるものから次の操作を示す。詳細は各コマンドに任せる。
-}
module Interface.Presenter.Book.Status
    ( StoreState (..)
    , presentStatus
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (AccountId)
import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), PeriodStatus (..))
import Domain.Reconciliation (RecResult (..))
import Domain.Shared.Money (minor)
import Interface.Catalog.Cli.Status
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Query.StatusView (StatusView (..))


-- | 帳簿を開いた外殻が知っている、正本と同期の状態。
data StoreState = StoreState {
    storeTips :: Int
    , storeDiverged :: Bool
    , storeProblems :: Int
    , storePeers :: Int
    -- ^ 登録されているほかの端末の数（失効した端末を除く）
    , storeConnected :: Maybe Int
    -- ^ 接続中の端末の数。同期のプロセスが動いていなければ 'Nothing'
    }
    deriving stock (Eq, Show)


presentStatus :: Language -> (AccountId -> Text) -> StoreState -> StatusView -> [Text]
presentStatus lang accountText store v =
    [ say (BookLine (fromMaybe (say Unnamed) (statusBookName v)))
    , say case statusPeriod v of
        InPeriod (PeriodId p) Open -> PeriodOpen p
        InPeriod (PeriodId p) Closed -> PeriodClosed p
        NoFiscalYear -> PeriodNone
    , say CurrencyLine
    , say ObservationsHeading
    , say (Imported (statusObservations v))
    , say (Unresolved (statusUnresolved v))
    , say AccountingHeading
    , say (Proposed (statusProposedDecisions v))
    , say (Drafts (statusDraftJournals v))
    , say EvidenceHeading
    , say (Missing (statusMissingEvidence v))
    , say PreservationHeading
    , say (Electronic (statusElectronic v))
    , say (PreservationOpen (statusPreservationOpen v))
    , say (DraftRules (statusDraftRules v))
    , say OpenItemsHeading
    , say (Payables (groupDigits (statusPayables v)))
    , say (Receivables (groupDigits (statusReceivables v)))
    , say (Overdue (statusOverdue v))
    , say ReconciliationHeading
    ]
        <> case statusReconciled v of
            [] -> [say ReconciliationNone]
            rows -> concatMap reconciled rows
        <> closing
        <> [ say IntegrityHeading
           , say (Tips (storeTips store))
           , say
                (maybe (PeersStopped (storePeers store)) (`PeersConnected` storePeers store) (storeConnected store))
           , say (if storeDiverged store then Diverged else Single)
           , say (if storeProblems store > 0 then Problems (storeProblems store) else Sound)
           , say NextHeading
           ]
        <> case next of
            [] -> [say NothingToDo]
            actions -> actions
    where
        say = statusText lang
        reconciled (account, day, result) =
            [ say (ReconciledAccount (accountText account) (T.show day))
            , say (maybe StatementUnknown (StatementAmount . yen) (statementBalance result))
            , say (LedgerAmount (yen (ledgerBalance result)))
            ]
                <> [say (DifferenceAmount (yen d)) | Just d <- [difference result]]
        yen = groupDigits . minor
        closing =
            [ line
            | Just (blocking, acknowledge) <- [statusClosing v]
            , line <-
                [ say ClosingHeading
                , say
                    if blocking > 0
                        then ClosingNotReady blocking
                        else if acknowledge > 0 then ClosingNeedsAck acknowledge else ClosingReady
                ]
            ]
        next =
            [say CreateYear | statusPeriod v == NoFiscalYear]
                <> map (nextActionText lang) (statusNext v)
