{-# LANGUAGE TemplateHaskell #-}

{- | 文言：帳簿の検査・ロックの解除・バックアップ・復元（設計書 9.4・9.5.3・9.14、UX-019）。
文言の正本は @messages/book/maintenance/@ の JSON 定義（キーは構成子名）。
-}
module Interface.Catalog.Book.Maintenance
    ( MaintenanceMessage (..)
    , maintenanceText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)

import Interface.Catalog.Failure qualified as Failure


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/book/maintenance"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data MaintenanceMessage
    = -- | 正本の Tx の数・末端の数
      BookChecked Int Int
    | NoBookYet
    | -- | 完全性の問題（規則の名前）
      IntegrityErrors Text
    | ViewOnly
    | -- | Manifest の更新の前に中断した Tx の数
      PendingTxs Int
    | -- | 正本に含めない Tx の数
      UnreachableTxs Int
    | -- | 自端末の Manifest の番号・以前に受け入れた番号
      RolledBack Int Int
    | -- | この端末が書いたものと内容が違う自端末の Manifest の番号
      Replaced Int
    | SyncToCheck
    | -- | 記録の写しが、検証し直した結果と違った（作り直した）
      CopiesDiffered
    | -- | 受け入れた Manifest の番号の記録を読めない
      SeenUnreadable
    | AttestationSkippedMessage
    | AttestationFailedMessage
    | MissingRecordKey Text
    | EnvelopesUndeliveredMessage
    | RecoveryChoiceUnconfirmedMessage
    | RecoveryDivergedMessage
    | StorageWarningMessage
    | -- | 中断で残った一時ファイル
      Leftover Text
    | RemoveLeftovers
    | CheckLimits
    | NoLock
    | -- | 解除したロックのプロセス・端末・取得日時
      LockReleased Text Text Text
    | -- | バックアップ：書いたフォルダ・オブジェクトの数・Tx の数
      BackupWritten Text Int Int
    | -- | 含めなかった原本の数
      OriginalsLeft Int
    | -- | 原本を置いてある保存先（ID・種類）と、そこにある原本の数
      OriginalsStoredAt Text Text Int
    | -- | どの保存先にあるか記録のない原本の数
      OriginalsWithoutPlace Int
    | NoOriginals
    | OriginalsNeverIncluded
    | BackupHandling
    | -- | 照合したオブジェクトの数
      BackupIntact Int
    | -- | 復元：フォルダ・Tx の数
      Restored Text Int
    | RestoredMatches
    | -- | バックアップを作った日時
      TakenAt Text
    | -- | 復元した Tx の数と、バックアップした時の Tx の数
      RestoredNotTheSame Int Int
    | RegisterBeforeSync
    | RestoredAwaitingKeysMessage Text Int
    | SyncBeforeBackup
    | BookUnreadable
    | NotABookFolder Text
    | AlreadyThere Text
    | NotABackupFolder Text Text
    | BackupMismatch
    | MissingItem Text
    | AlteredItem Text
    | UnlistedItem Text
    | LinkedItem Text
    | ForeignBookIdentity
    | RestoredBookUnreadable
    | MaintenanceFailed Text
    deriving stock (Eq, Show)


maintenanceText :: Language -> MaintenanceMessage -> Text
maintenanceText lang = \case
    BookChecked txs tips -> bookChecked loc tips txs
    NoBookYet -> noBookYet loc
    IntegrityErrors names -> integrityErrors loc names
    ViewOnly -> viewOnly loc
    PendingTxs n -> pendingTxs loc n
    UnreachableTxs n -> unreachableTxs loc n
    RolledBack now before -> rolledBack loc now before
    Replaced number -> replaced loc number
    CopiesDiffered -> copiesDiffered loc
    SyncToCheck -> syncToCheck loc
    SeenUnreadable -> seenUnreadable loc
    AttestationSkippedMessage -> attestationSkipped loc
    AttestationFailedMessage -> attestationFailed loc
    MissingRecordKey name -> Failure.failureText lang (Failure.RecordKeyMissing name)
    EnvelopesUndeliveredMessage -> envelopesUndelivered loc
    RecoveryChoiceUnconfirmedMessage -> recoveryChoiceUnconfirmed loc
    RecoveryDivergedMessage -> recoveryDiverged loc
    StorageWarningMessage -> storageWarning loc
    Leftover path -> leftover loc path
    RemoveLeftovers -> removeLeftovers loc
    CheckLimits -> checkLimits loc
    NoLock -> noLock loc
    LockReleased pid peer since -> lockReleased loc peer pid since
    BackupWritten path objects txs -> backupWritten loc path objects txs
    OriginalsLeft n -> originalsLeft loc n
    OriginalsStoredAt store kind n -> originalsStoredAt loc n kind store
    OriginalsWithoutPlace n -> originalsWithoutPlace loc n
    NoOriginals -> noOriginals loc
    OriginalsNeverIncluded -> originalsNeverIncluded loc
    BackupHandling -> backupHandling loc
    BackupIntact n -> backupIntact loc n
    Restored dir txs -> restored loc dir txs
    RestoredMatches -> restoredMatches loc
    TakenAt at -> takenAt loc at
    RestoredNotTheSame got wanted -> restoredNotTheSame loc got wanted
    RegisterBeforeSync -> registerBeforeSync loc
    RestoredAwaitingKeysMessage dir objects -> restoredAwaitingKeys loc dir objects
    SyncBeforeBackup -> syncBeforeBackup loc
    BookUnreadable -> bookUnreadable loc
    NotABookFolder path -> notABookFolder loc path
    AlreadyThere path -> alreadyThere loc path
    NotABackupFolder path reason -> notABackupFolder loc path reason
    BackupMismatch -> backupMismatch loc
    MissingItem path -> missingItem loc path
    AlteredItem path -> alteredItem loc path
    UnlistedItem path -> unlistedItem loc path
    LinkedItem path -> linkedItem loc path
    ForeignBookIdentity -> foreignBookIdentity loc
    RestoredBookUnreadable -> restoredBookUnreadable loc
    MaintenanceFailed reason -> maintenanceFailed loc reason
    where
        loc = localeOf lang
