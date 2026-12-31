{-# LANGUAGE PatternSynonyms #-}

{- | 開いている帳簿：純粋なユースケースを包む IO の外殻（Functional Core, Imperative Shell。設計書 3.2）。

帳簿を読み込み（'openBook'）、ユースケースに時計・時間帯・新しい識別子・主体を渡し、確定した Tx を
Canonical Store に追記する（'runUseCase'）。ドメインとユースケースは永続化を知らず、状態を引数で受け取って
イベントと新しい状態を返すだけである。読込と追記はここで一度ずつ行う（設計書 10.3）。
プレゼンテーション層が使ってよい Infrastructure はこのモジュールだけで、@Store.*@ を直接使わない。
-}
module Infrastructure.OpenBook.Session
    ( OpenBook (..)
    , Failure (..)
    , StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LoadReport (..)
    , RollbackSign (..)
    , openBook
    , missingRecordKeyNames
    , reopenBook

      -- * 仮想帳簿（6.24.8）
    , BookSource (..)
    , openWorkingBook
    , openedSandboxView
    , sandboxViewAsOf
    , createSandboxBook
    , listSandboxes
    , selectSandbox
    , leaveSandbox
    , discardSandboxBook
    , openedSelection
    , KeyStore
    , osKeyStore
    , UseCase
    , runUseCase
    , prepareUseCase
    , planUseCase
    , prepareConfirmed
    , prepareRecovery
    , prepareInvitation
    , ProofCeremony
    , Prepared
    , preparedTx
    , saveCommitted
    , Presence (..)
    , ApprovalRequest (..)
    , ApprovalFailure (..)

      -- * 帳簿の検査・ロックの解除・バックアップと復元（9.4・9.5.3・9.14）
    , BookCheck (..)
    , RecordNotice
    , data BehindControl
    , data ControlUnconfirmed
    , data AttestationSkipped
    , data AttestationFailed
    , data EnvelopesUndelivered
    , data WitnessContradiction
    , data DiscardFailed
    , data MergeFailed
    , data RecoveryChoiceUnconfirmed
    , data RecoveryDiverged
    , data StorageNotice
    , checkBook
    , LockOwner (..)
    , unlockBook
    , loadLock
    , BackupError (..)
    , BackupDamage (..)
    , BackupReport (..)
    , RestoreReport (..)
    , Restored (..)
    , backupBook
    , verifyBackup
    , restoreBook
    , initializeBook
    , migrateBook
    , RecoveryCode
    , newRecoveryCode
    , recoveryWords
    , prepareBook
    , RecoveryCheck (..)
    , chooseRecoveryCheck
    , isConfirmedBy
    , displayRecoveryCode
    , readRecoveryCode
    , recoverBookKeys
    , rotateBookKeys
    )
where

import Infrastructure.Backup
    ( BackupDamage (..)
    , BackupError (..)
    , BackupReport (..)
    , RestoreReport (..)
    , Restored (..)
    , backupBook
    , restoreBook
    , verifyBackup
    )
import Infrastructure.Crypto.KeyStore (KeyStore, osKeyStore)
import Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , displayRecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , recoveryWords
    )
import Infrastructure.Crypto.RecoveryCheck (RecoveryCheck (..), chooseRecoveryCheck, isConfirmedBy)
import Infrastructure.OpenBook.Session.Check
import Infrastructure.OpenBook.Session.Lineage (missingRecordKeyNames)
import Infrastructure.OpenBook.Session.Sandbox
import Infrastructure.OpenBook.Session.State
import Infrastructure.OpenBook.Session.UseCase
import Infrastructure.Presence (ApprovalFailure (..), ApprovalRequest (..), Presence (..))
import Infrastructure.Store.Initialize (initializeBook, recoverBookKeys, rotateBookKeys)
import Infrastructure.Store.Manifest (RollbackSign (..))
import Infrastructure.Store.Migration (migrateBook)
import Infrastructure.Store.Tx
    ( IntegrityProblem (..)
    , LoadReport (..)
    , LockOwner (..)
    , StoreError (..)
    , StoreReason (..)
    , loadLock
    )

