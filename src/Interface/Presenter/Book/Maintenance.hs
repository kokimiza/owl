{- | プレゼンター：帳簿の検査・ロックの解除・バックアップ・復元の結果を、示す行と終了コード（11.6）にする。

検査は Error（終了コード 1）・Warning（3）・Info を分け、署名検証の範囲と限界を必ず示す（9.4.3、NFR-SEC-009）。
環境の失敗は 4。
-}
module Interface.Presenter.Book.Maintenance
    ( Outcome (..)
    , integrityWarnings
    , noticeWarnings
    , bookWarnings
    , checkWarnings
    , storeFailure
    , presentUnlock
    , presentBackup
    , presentVerify
    , presentRestore
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Storage (providerType, storageId, storageInput)
import Infrastructure.OpenBook
import Interface.Catalog.Book.Maintenance
import Interface.Catalog.Cli.Originals (providerText)
import Interface.Catalog.Failure.Reason (storeReasonText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.NetworkPulse (TrustCheck (..))
import Query.OriginalPlacesView (OriginalPlacesView (..))


-- | 示す知らせと、終了コード。
data Outcome = Outcome {
    outcomeNotice :: Notice
    , outcomeExit :: Int
    }
    deriving stock (Eq, Show)


{- | 読込で分かった警告（9.4.3・9.5.3）を、一件ずつ、内容と確かめ方の文にする。
@owl check@・@owl status@・@owl doctor@ は同じ判定を使う（一方だけが「問題なし」と言わないように）。
-}
integrityWarnings :: LoadReport -> [[MaintenanceMessage]]
integrityWarnings report =
    [[UnreachableTxs (length (reportUnreachable report))] | not (null (reportUnreachable report))]
        <> [[suspected sign, SyncToCheck] | Just sign <- [reportRollback report]]
        <> [[SeenUnreadable, SyncToCheck] | reportSeenLost report]
        <> [[CopiesDiffered] | reportCopiesDiffer report]
        <> [[Leftover (T.pack path), RemoveLeftovers] | path <- reportLeftovers report]
    where
        suspected = \case
            OlderThanSeen now before -> RolledBack (fromIntegral now) (fromIntegral before)
            DiffersFromSeen number -> Replaced (fromIntegral number)


-- | 記録を開いたときの注意を、すべて警告の文にする。種類を落とさない。
noticeWarnings :: [RecordNotice] -> [[MaintenanceMessage]]
noticeWarnings = map \case
    BehindControl -> [SyncToCheck]
    ControlUnconfirmed -> [SeenUnreadable, SyncToCheck]
    AttestationSkipped -> [AttestationSkippedMessage]
    AttestationFailed -> [AttestationFailedMessage]
    EnvelopesUndelivered -> [EnvelopesUndeliveredMessage]
    WitnessContradiction -> [SyncToCheck]
    DiscardFailed -> [SyncToCheck]
    MergeFailed -> [SyncToCheck]
    RecoveryChoiceUnconfirmed -> [RecoveryChoiceUnconfirmedMessage]
    RecoveryDiverged -> [RecoveryDivergedMessage]
    StorageNotice _ -> [StorageWarningMessage]


-- | 開いた帳簿の注意（'openedChecks'）を、すべて警告の文にする。
checkWarnings :: [TrustCheck] -> [[MaintenanceMessage]]
checkWarnings checks =
    concatMap
        ( \case
            BehindControlFound -> [[SyncToCheck]]
            ControlUnconfirmedFound -> [[SeenUnreadable, SyncToCheck]]
            AttestationSkippedFound -> [[AttestationSkippedMessage]]
            AttestationFailedFound -> [[AttestationFailedMessage]]
            EnvelopesUndeliveredFound -> [[EnvelopesUndeliveredMessage]]
            WitnessContradictionFound -> [[SyncToCheck]]
            DiscardFailedFound -> [[SyncToCheck]]
            MergeFailedFound -> [[SyncToCheck]]
            RecoveryChoiceUnconfirmedFound -> [[RecoveryChoiceUnconfirmedMessage]]
            RecoveryDivergedFound -> [[RecoveryDivergedMessage]]
            StorageNoticeFound _ _ -> [[StorageWarningMessage]]
            _ -> []
        )
        checks


presentUnlock :: Language -> Either StoreError (Maybe LockOwner) -> Outcome
presentUnlock lang = \case
    Left e -> storeFailure lang e
    Right Nothing -> done lang [NoLock]
    Right (Just o) ->
        done
            lang
            [ LockReleased
                (T.show (ownerProcess o))
                (UUID.toText (ownerPeer o))
                (shownTime (ownerSince o))
            ]


presentBackup :: Language -> Either BackupError BackupReport -> Outcome
presentBackup lang = \case
    Left e -> backupFailure lang e
    Right r ->
        done
            lang
            ( BackupWritten (T.pack (backupPath r)) (backupObjects r) (backupTxCount r)
                : originalsLeft lang (backupOriginals r)
                    <> [BackupHandling]
            )


presentVerify :: Language -> Either BackupError Int -> Outcome
presentVerify lang = \case
    Left e -> backupFailure lang e
    Right n -> done lang [BackupIntact n]


presentRestore :: Language -> Either BackupError Restored -> Outcome
presentRestore lang = \case
    Left e -> backupFailure lang e
    Right (RestoredAwaitingKeys dir objects at) ->
        done
            lang
            [RestoredAwaitingKeysMessage (T.pack dir) objects, TakenAt (shownTime at), OriginalsNeverIncluded]
    Right (RestoredVerified r) ->
        done
            lang
            ( [ Restored (T.pack (restoredPath r)) (restoredTxCount r)
              , TakenAt (shownTime (restoredBackupAt r))
              , RestoredMatches
              ]
                <> originalsLeft lang (restoredOriginals r)
                <> [RegisterBeforeSync]
            )


-- * 内部


-- | 含めていない原本の数と、保全すべき保存先（NFR-BKP-002）。
originalsLeft :: Language -> OriginalPlacesView -> [MaintenanceMessage]
originalsLeft lang places
    | originalCount places == 0 = [NoOriginals]
    | otherwise =
        OriginalsLeft (originalCount places)
            : [ OriginalsStoredAt
                    (displayIdAmong stores (storageId provider))
                    (providerText lang (providerType (storageInput provider)))
                    held
              | (provider, held) <- originalsAt places
              ]
                <> [ OriginalsWithoutPlace lost
                   | let
                        lost = originalsWithoutPlace places
                   , lost > 0
                   ]
    where
        stores = map (storageId . fst) (originalsAt places)


shownTime :: UTCTime -> Text
shownTime = T.pack . iso8601Show


done :: Language -> [MaintenanceMessage] -> Outcome
done lang messages = Outcome (Notice Succeeded (map (maintenanceText lang) messages)) 0


storeFailure :: Language -> StoreError -> Outcome
storeFailure lang e = Outcome (presentFailure lang plainLabels (NotSaved e)) 4


backupFailure :: Language -> BackupError -> Outcome
backupFailure lang e = Outcome (Notice Failed (lines' e)) 4
    where
        say = maintenanceText lang
        lines' = \case
            BackupAwaitingRegistration -> [say SyncBeforeBackup]
            BackupStore s -> say BookUnreadable : noticeLines (presentFailure lang plainLabels (NotSaved s))
            NotABook path -> [say (NotABookFolder (T.pack path))]
            TargetExists path -> [say (AlreadyThere (T.pack path))]
            NotABackup path reason -> [say (NotABackupFolder (T.pack path) (storeReasonText lang reason))]
            BackupDamaged damage -> say BackupMismatch : map (say . damaged) damage
            RestoredUnreadable s -> say RestoredBookUnreadable : noticeLines (presentFailure lang plainLabels (NotSaved s))
            RestoredDiffers got wanted -> [say (RestoredNotTheSame got wanted)]
            BackupFailed reason -> [say (MaintenanceFailed (storeReasonText lang reason))]
        damaged = \case
            MissingFile path -> MissingItem (T.pack path)
            AlteredFile path -> AlteredItem (T.pack path)
            UnlistedFile path -> UnlistedItem (T.pack path)
            LinkedFile path -> LinkedItem (T.pack path)
            ForeignIdentity -> ForeignBookIdentity


-- | 一部しか読めない帳簿を正常と案内しない。鍵の名前は現在の記録からだけ取る。
bookWarnings :: OpenBook -> [[MaintenanceMessage]]
bookWarnings book =
    integrityWarnings (openedReport book)
        <> [[MissingRecordKey name] | name <- foldMap missingRecordKeyNames (openedLineage book)]
