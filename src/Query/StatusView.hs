{- | 帳簿の状態（@owl status@、FR-BOOK-005・UX-004・UX-005、要件定義書 17.3）。

帳簿の識別・今日の会計期間・未処理事項の件数を一つにまとめ、件数のあるものから次に行う操作を示す。
同期と正本の整合の状態は、帳簿を開いた外殻が持つので、呼び出し側が添える。
-}
module Query.StatusView
    ( StatusView (..)
    , NextAction (..)
    , statusView
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map

import Domain.Book
import Domain.Book.Account (AccountId)
import Domain.Book.Context (findBookPeriod)
import Domain.Decision (DecisionStatus (Proposed), allDecisions, decisionStatus)
import Domain.Ingestion
    ( allObservations
    , findUnresolvedObservations
    , observationNormalized
    , rowDate
    )
import Domain.Ledger.Journal (accountingDate, findDraftEntries)
import Domain.LegalRule (LegalRule (..), adoptedRuleSets, ruleSetRules)
import Domain.LegalRule.Ref (ReviewStatus (Draft))
import Domain.Period.FiscalYear
    ( PeriodId (..)
    , PeriodLookupResult (..)
    , PeriodStatus (Closed)
    , findNamedRange
    )
import Domain.Reconciliation
    ( RecResult
    , ReconciliationStatus (ReconciliationConfirmedStatus)
    , allReconciliations
    , reconciliationAccount
    , reconciliationCoverage
    , reconciliationStatus
    )
import Domain.Shared.Check (checkStatus, isBlocking, requiresAcknowledgement)
import Domain.Shared.DateRange (DateRange, containsDay, rangeEnd, rangeStart)
import Query.FinancialView
    ( ClearingRow (..)
    , PendingKind (..)
    , PendingRow (..)
    , clearingRows
    , countPostedAfter
    , pendingItems
    )
import Query.OriginalPlacesView (singleLocationCount)
import Query.PreservationView (electronicRows, isSettled, rowTransactionDay)

import Domain.Book.Account qualified as Account


-- | 次に行う操作（件数のあるものだけ、急ぐものから）。
data NextAction
    = -- | 取り込んだ明細を事実と対応付ける（@owl match@）
      ResolveObservations
    | -- | 提案された会計判断を確定する（@owl review@）
      ConfirmDecisions
    | -- | 下書きの仕訳を転記する（@owl post@）
      PostDrafts
    | -- | 証憑を付けるか、証憑不要の理由を記録する（@owl evidence@）
      AttachEvidence
    | -- | 支払期日を過ぎた未消込の明細を確かめる（@owl items --overdue@）
      SettleOverdue
    | -- | 電子取引データの保存要件を確かめる（@owl compliance status@）
      ReviewPreservation
    | -- | 下書きの法令の規則に拠る判定を確かめる（@owl compliance rules@）
      ReviewDraftRules
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data StatusView = StatusView {
    statusBookName :: Maybe Text
    , statusPeriod :: PeriodLookupResult
    -- ^ @today@ を含む会計期間と、その状態
    , statusAsOf :: Day
    -- ^ 未消込・期限超過・照合を集計した日
    , statusLater :: Int
    -- ^ その日より後の会計日の、転記済みの仕訳の数（集計に入らないもの）
    , statusObservations :: Int
    , statusUnresolved :: Int
    , statusProposedDecisions :: Int
    , statusDraftJournals :: Int
    , statusMissingEvidence :: Int
    , statusSingleLocation :: Int
    , statusOverdue :: Int
    , statusElectronic :: Int
    -- ^ 電子取引データとして保存する証憑
    , statusPreservationOpen :: Int
    -- ^ そのうち、最新の評価が適合・対象外でないか、その評価が成り立たなくなったもの（未評価・要確認を含む）
    , statusDraftRules :: Int
    -- ^ 採用した規則のうち、一次資料での確認がまだのもの
    , statusPayables :: Integer
    -- ^ 未決済の債務（負債の科目の未消込明細の残り）
    , statusReceivables :: Integer
    -- ^ 未決済の債権（資産の科目の未消込明細の残り）
    , statusReconciled :: [(AccountId, Day, RecResult)]
    -- ^ 科目ごとの、最後の確定した照合の対象期間の末日と結果
    , statusClosing :: Maybe (Int, Int)
    -- ^ 締められない検証の数と、承認が要る検証の数。締め済みか期間がなければ 'Nothing'
    , statusNext :: [NextAction]
    }
    deriving stock (Eq, Show)


{- | 会計期間を指定すればその期間、省けば @today@ を含む期間の状態。
@now@ は、原本の照合からの日数を数える時刻。
期間を指定すると、明細・下書き・証憑のない仕訳は期間内のものだけを数え、未消込と照合は期間の末日
（期間の途中なら @today@）の時点で示す。省けば、帳簿全体の今の件数を数える。
-}
statusView :: Maybe DateRange -> Day -> UTCTime -> BookState -> StatusView
statusView chosen today now state =
    StatusView {
        statusBookName = bookName . bookContents <$> bookIdentity state
        , statusPeriod = period
        , statusAsOf = asOf
        , statusLater = countPostedAfter asOf state
        , statusObservations = length observations
        , statusUnresolved = unresolved
        , statusProposedDecisions = proposed
        , statusDraftJournals = drafts
        , statusMissingEvidence = pendingOf PendingEvidence
        , statusSingleLocation = singleLocationCount state
        , statusOverdue = overdue
        , statusElectronic = length electronic
        , statusPreservationOpen = preservationOpen
        , statusDraftRules = draftRules
        , statusPayables = openOf Account.Liability
        , statusReceivables = openOf Account.Asset
        , statusReconciled = reconciled
        , statusClosing = closing
        , statusNext =
            [ action
            | (action, count) <-
                [ (ResolveObservations, unresolved)
                , (ConfirmDecisions, proposed)
                , (PostDrafts, drafts)
                , (AttachEvidence, pendingOf PendingEvidence)
                , (SettleOverdue, overdue)
                , (ReviewPreservation, preservationOpen)
                , (ReviewDraftRules, draftRules)
                ]
            , count > 0
            ]
        }
    where
        period = findBookPeriod state (maybe today rangeStart chosen)
        -- 締めの検証の対象の期間
        range = case (chosen, period) of
            (Just r, _) -> Just r
            (Nothing, InPeriod (PeriodId name) _) -> findNamedRange name (bookYears state)
            (Nothing, NoFiscalYear) -> Nothing
        -- まだ始まっていない期間を指定したときは、その期間の末日で見る
        asOf = case chosen of
            Just r | rangeStart r <= today -> min today (rangeEnd r)
            Just r -> rangeEnd r
            Nothing -> today
        within day = maybe True (`containsDay` day) chosen
        observations = [o | o <- allObservations (bookIngestion state), within (rowDate (observationNormalized o))]
        unresolved =
            length
                [ o
                | o <- findUnresolvedObservations (bookIngestion state)
                , within (rowDate (observationNormalized o))
                ]
        proposed = length [d | d <- allDecisions (bookDecisions state), decisionStatus d == Proposed]
        drafts = length [e | e <- findDraftEntries (bookLedger state), within (accountingDate e)]
        pending = pendingItems asOf state
        pendingOf kind = length [row | row <- pending, pendingKind row == kind, maybe True within (pendingDate row)]
        openItems = clearingRows asOf state
        overdue = length (filter clearingOverdue openItems)
        openOf element = sum [clearingRemaining r | r <- openItems, clearingAccountType r == element]
        reconciled =
            [ (account, rangeEnd (reconciliationCoverage r), result)
            | (account, r) <-
                Map.toList
                    ( Map.fromListWith
                        later
                        [ (reconciliationAccount r, r)
                        | r <- allReconciliations (bookReconciliation state)
                        , rangeEnd (reconciliationCoverage r) <= asOf
                        , ReconciliationConfirmedStatus _ _ <- [reconciliationStatus r]
                        ]
                    )
            , ReconciliationConfirmedStatus _ result <- [reconciliationStatus r]
            ]
        later a b = if rangeEnd (reconciliationCoverage a) >= rangeEnd (reconciliationCoverage b) then a else b
        closing = case period of
            InPeriod _ Closed -> Nothing
            _ ->
                ( \r ->
                    let
                        checks = readiness emptyCheckInputs {checkedAt = Just now} r state
                    in
                        (countOf isBlocking checks, countOf requiresAcknowledgement checks)
                )
                    <$> range
        countOf test checks = length (filter (test . checkStatus) checks)
        electronic = filter (within . rowTransactionDay) (electronicRows now state)
        preservationOpen = length (filter (not . isSettled) electronic)
        draftRules =
            length
                ( nubOrd
                    [ (ruleId r, ruleVersion r)
                    | set <- adoptedRuleSets (bookLegalRules state)
                    , r <- ruleSetRules set
                    , review r == Draft
                    ]
                )
