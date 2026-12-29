-- | 帳簿と原本への操作をプレゼンテーション層に公開する。
module Infrastructure.OpenBook
    ( module Infrastructure.OpenBook.Actor
    , module Infrastructure.OpenBook.Peers
    , module Infrastructure.OpenBook.Redaction
    , module Infrastructure.OpenBook.Session

      -- * パスキーの儀式（6.25.8。hasskey を使う入口は基盤層だけ）
    , PasskeyFailure (..)
    , PasskeyProblem (..)
    , passkeyProblem
    , registerPasskey
    , Options
    , StoredCredential
    , authenticatePasskey
    , authenticateStoredCredential
    , passkeyOptions
    , phonePresence
    , PhoneStep (..)
    , phoneOptions
    , phoneSignIn
    , approvalCandidates
    , cancellable
    , module Infrastructure.Originals
    , module Infrastructure.StatedSchedule
    , module Infrastructure.Statement
    , openLocator
    , scanOriginals
    , NasProtocol (..)
    , S3Config
    , mkS3Config
    , S3Credentials (..)
    , ScanReport (..)
    , ScanOutcomeKind (..)
    , module Infrastructure.ExportFile
    , module Infrastructure.Sync.Control

      -- * 同期（競合・Quarantine・件数・原本の取得、設計書 9.11）
    , ConflictKind (..)
    , ConflictReport (..)
    , TrialBalanceDifference (..)
    , MergeError (..)
    , QuarantineReason (..)
    , Quarantined (..)
    , syncConflicts
    , resolveConflict
    , ResolveFailure (..)
    , listQuarantine
    , discardQuarantine
    , syncCounts
    , RevocationReview (..)
    , revocationReview
    , devicesUsedBy
    , quarantineWaiting
    , FetchError (..)
    , FetchResult (..)
    , fetchOriginal
    , RuleDataError (..)
    , loadRuleSet
    , bundledRulesDir
    , renderQrCode
    , Elapsed (..)
    , timed
    , Stage (..)
    , measure
    , drainTimings
    , TimingSink
    , newTimingSink
    )
where

import Data.Text (Text)
import Hasskey (Options (..), Progress (..), StoredCredential, defaultOptions, qrSessionUri)

import Domain.Actor
    ( ActorId
    , approvalCandidates
    , assertedEvidence
    )
import Domain.Book.Merge
    ( ConflictKind (..)
    , ConflictReport (..)
    , MergeError (..)
    , TrialBalanceDifference (..)
    )
import Domain.Event (DomainEvent)
import Infrastructure.ExportFile
import Infrastructure.OpenBook.Actor
import Infrastructure.OpenBook.Peers
import Infrastructure.OpenBook.Redaction
import Infrastructure.OpenBook.Session
import Infrastructure.Originals
import Infrastructure.Passkey
    ( PasskeyFailure (..)
    , PasskeyProblem (..)
    , authenticatePasskey
    , authenticateStoredCredential
    , passkeyProblem
    , registerPasskey
    )
import Infrastructure.Presence (cancellable)
import Infrastructure.QrCode (renderQrCode)
import Infrastructure.RuleData (RuleDataError (..), bundledRulesDir, loadRuleSet)
import Infrastructure.StatedSchedule
import Infrastructure.Statement
import Infrastructure.Storage.Nas (NasProtocol (..))
import Infrastructure.Storage.S3 (S3Config, S3Credentials (..), mkS3Config)
import Infrastructure.Storage.Scan (ScanOutcomeKind (..), ScanReport (..), scanOriginals)
import Infrastructure.Store.BookKey (openLocator)
import Infrastructure.Sync.Control (SyncFailure (..), startSync, stopSync, syncBook, syncReport)
import Infrastructure.Sync.Fetch (FetchError (..), FetchResult (..), fetchOriginal)
import Infrastructure.Sync.Overview
    ( RevocationReview (..)
    , devicesUsedBy
    , quarantineWaiting
    , revocationReview
    , syncCounts
    )
import Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , ResolveFailure (..)
    , discardQuarantine
    , listQuarantine
    , resolveConflict
    , syncConflicts
    )
import Infrastructure.Timing
    ( Elapsed (..)
    , Stage (..)
    , TimingSink
    , drainTimings
    , measure
    , newTimingSink
    , timed
    )


-- Session は保存先に依存する操作からも使うため、再公開はこの入口だけで行う。

-- | スマートフォンとの本人確認の既定（QR を標準出力に示す）。
passkeyOptions :: Options
passkeyOptions = defaultOptions


-- | スマートフォンでの確認の進み具合（画面に示す）。
data PhoneStep
    = -- | 読み取らせる QR（端末に表示する文字の図）。内容は一度きりの秘密なので、ログに残さない
      ShowQr Text
    | AwaitingPhone
    | PhoneFound
    | PhoneConnected


-- | QR と進み具合を、標準出力ではなく @notify@ に渡す。
phoneOptions :: (PhoneStep -> IO ()) -> Options
phoneOptions notify =
    defaultOptions {
        optionShowQR = \session -> case renderQrCode (qrSessionUri session) of
            Just image -> Right <$> notify (ShowQr image)
            Nothing -> optionShowQR defaultOptions session
        , optionProgress =
            notify . \case
                WaitingForPhone -> AwaitingPhone
                PhoneNearby -> PhoneFound
                ChannelEstablished -> PhoneConnected
        }


-- | スマートフォンで本人確認するサインイン。
phoneSignIn :: Options -> SignInCeremony
phoneSignIn = authenticatePasskey


{- | スマートフォンでの承認。承認の対象（Tx のイベント）を @announce@ で示してから QR を出す。

承認を求められるまで通信は始めない（FR-ACT-008）。
-}
phonePresence :: Options -> ([DomainEvent] -> IO ()) -> Maybe ActorId -> Bool -> Presence
phonePresence options announce actor always = Presence actor always \request -> do
    announce (requestEvents request)
    fmap (assertedEvidence . snd)
        <$> authenticatePasskey
            options
            (requestOrganization request)
            (requestDigest request)
            (map (requestApprover request,) (requestCredentials request))
