-- | 競合と解決の結果（設計書 9.11.7）。
module Interface.Presenter.Sync.Service.Conflict
    ( presentConflicts
    , conflictKindText
    , presentResolved
    , presentResolveNoConflict
    , presentResolveMergeable
    , presentResolveBadTip
    , presentResolveAmbiguous
    , presentMergeError
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (toList)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Error (AppError (TransactionRejected))
import Domain.Shared.Check (Finding (..), checkFindings, checkId)
import Domain.Shared.Id (Id (..), Kind (KPeer, KTx), displayId)
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Ref (displayRef)
import Domain.Shared.TaxPeriod (taxPeriodText)
import Infrastructure.OpenBook
    ( ConflictKind (..)
    , ConflictReport (..)
    , Failure (NotSaved, Refused)
    , MergeError (..)
    , StoreError (StoreLineage)
    , TrialBalanceDifference (..)
    )
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (checkLineText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sync.Service.Common
import Query.NetworkPulse (TrustCheck)


-- | 競合の確認（FR-DST-008）。系列ごとの Tx と記録した端末、競合の種類を示す。
presentConflicts
    :: Language -> Maybe (ConflictReport, [(Id 'KTx, UUID)]) -> Outcome
presentConflicts lang = \case
    Nothing -> succeeded [noConflictText lang]
    Just (report, txPeers)
        | null (conflictKinds report) ->
            succeeded [mergeableDivergenceText lang (length tips)]
        | otherwise ->
            warned
                ( [conflictHeadingText lang (length tips)]
                    <> concatMap branchLines (conflictBranches report)
                    <> map (conflictKindText lang displayTx) (conflictKinds report)
                    <> trialBalanceLines
                    <> [conflictGuidanceText lang]
                )
        where
            tips = toList (conflictTips report)
            allTxs = nubOrd (tips <> concatMap snd (conflictBranches report))
            displayTx = displayIdAmong allTxs
            knownPeers = nubOrd (map (Id :: UUID -> Id 'KPeer) (map snd txPeers))
            peerOf tx = case lookup tx txPeers of
                Just peer ->
                    T.unwords
                        [displayIdAmong knownPeers (Id peer), UUID.toText peer]
                Nothing -> quarantineUnknownText lang
            branchLines (tip, txs) =
                branchTipText
                    lang
                    (displayTx tip)
                    (UUID.toText (unId tip))
                    (length txs)
                    : [branchTxText lang (displayTx tx) (peerOf tx) | tx <- txs]
            trialBalanceLines = case conflictTrialBalance report of
                [] -> [conflictNoTrialBalanceDiffText lang]
                diffs -> map diffLine diffs
            diffLine d =
                conflictTrialBalanceDiffText
                    lang
                    (T.unwords (filter (not . T.null) [diffAccountCode d, diffAccountName d]))
                    ( T.intercalate
                        (conflictTrialBalanceSeparatorText lang)
                        [ conflictTrialBalanceBalanceText lang (displayTx tip) (groupDigits balance)
                        | (tip, balance) <- diffBalances d
                        ]
                    )
            unId (Id u) = u


-- | 競合の種類と、それを起こした記録・Tx・検証。
conflictKindText :: Language -> (Id 'KTx -> Text) -> ConflictKind -> Text
conflictKindText lang displayTx = \case
    ConflictSameRecords records ->
        conflictSameRecordsText
            lang
            (T.unwords (map UUID.toText (toList records)))
    ConflictBookWide txs ->
        conflictBookWideText lang (T.unwords (map displayTx (toList txs)))
    ConflictErasure txs ->
        conflictErasureText lang (T.unwords (map displayTx (toList txs)))
    ConflictInvalid checks ->
        conflictInvalidText
            lang
            ( T.unwords
                [ T.unwords
                    ( checkId check
                        : foldMap found (checkFindings check)
                    )
                | check <- checks
                ]
            )
    where
        found = \case
            Finding refs -> map displayRef refs
            TaxAssessmentFinding i -> [displayId i]
            TaxPeriodFinding period -> [taxPeriodText period]


presentResolved :: Language -> Text -> [TrustCheck] -> Outcome
presentResolved lang tip notices =
    succeeded (resolveDoneText lang tip : map (checkLineText lang) notices)


presentResolveNoConflict :: Language -> Outcome
presentResolveNoConflict lang = Outcome (Notice Failed [resolveNoConflictText lang]) 1


presentResolveMergeable :: Language -> Outcome
presentResolveMergeable lang = Outcome (Notice Failed [resolveMergeableText lang]) 1


presentResolveBadTip :: Language -> Text -> Outcome
presentResolveBadTip lang tip = Outcome (Notice Failed [resolveBadTipText lang tip]) 2


presentResolveAmbiguous :: Language -> Text -> Outcome
presentResolveAmbiguous lang tip =
    Outcome (Notice Failed [resolveAmbiguousText lang tip]) 2


presentMergeError :: Language -> MergeError -> Outcome
presentMergeError lang = \case
    EmptyResolveReason -> Outcome (Notice Failed [resolveEmptyReasonText lang]) 2
    ResolveApprovalRequired -> Outcome (Notice Failed [resolveApprovalRequiredText lang]) 1
    NothingToMerge -> presentResolveNoConflict lang
    UnknownLocalTip tip -> presentResolveBadTip lang (displayIdAmong [tip] tip)
    SameRecords records -> conflicted (ConflictSameRecords records)
    BookWideChange txs -> conflicted (ConflictBookWide txs)
    ErasureRefused txs -> conflicted (ConflictErasure txs)
    MergedBookInvalid checks -> conflicted (ConflictInvalid checks)
    MergeLineage es -> unresolved (NotSaved (StoreLineage es))
    MergeReplayFailed e -> unresolved (Refused (TransactionRejected e))
    where
        notResolved detail = Outcome (Notice Failed [resolveFailedText lang detail]) 1
        conflicted = notResolved . conflictKindText lang (\tx -> displayIdAmong [tx] tx)
        unresolved = notResolved . T.unwords . noticeLines . presentFailure lang plainLabels
