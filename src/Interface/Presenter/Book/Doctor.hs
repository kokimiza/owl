{- | 環境の診断の表示（@owl doctor@、UX-022）。

診断した項目ごとに一行を示し、問題には直し方を添える。最後に問題の件数をまとめる。
帳簿の中身（未処理事項）は @owl status@ が示し、ここでは帳簿を使う環境だけを扱う。
-}
module Interface.Presenter.Book.Doctor
    ( Component (..)
    , Finding (..)
    , isProblem
    , presentDoctor
    )
where

import Data.Text (Text)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (Failure, LockOwner (..))
import Interface.Catalog.Book.Maintenance (MaintenanceMessage, maintenanceText)
import Interface.Catalog.Cli.Doctor
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- | owl と一緒に配る実行ファイル。
data Component = Hushway | Shittaka
    deriving stock (Eq, Show)


-- | 診断の一項目。
data Finding
    = DeviceFound UUID
    | DeviceBroken FilePath
    | ComponentPresent Component FilePath
    | ComponentAbsent Component FilePath
    | -- | 帳簿のフォルダ（絶対パス。AC-049）
      BookAt FilePath
    | NoBookHere
    | BookFailed Failure
    | KeysFound
    | StoreSound
    | StoreDamaged Int
    | -- | 読込で分かった警告（巻き戻しの疑いなど。'integrityWarnings'）
      StoreSuspect [[MaintenanceMessage]]
    | NoLockLeft
    | -- | 残ったロックの保持者（読めなければ 'Nothing'）
      LockRemains (Maybe LockOwner)
    | SyncServing
    | SyncIdle
    deriving stock (Eq, Show)


-- | 直す必要のある項目か（帳簿がないことと同期のプロセスの状態は知らせるだけ）。
isProblem :: Finding -> Bool
isProblem = \case
    DeviceBroken _ -> True
    ComponentAbsent _ _ -> True
    BookFailed _ -> True
    StoreDamaged _ -> True
    StoreSuspect _ -> True
    LockRemains _ -> True
    _ -> False


-- | 問題がなければ終了コード 0、あれば 1（11.6）。
presentDoctor :: Language -> [Finding] -> Outcome
presentDoctor lang findings
    | count == 0 = Outcome (Notice Succeeded (body <> [say Healthy])) 0
    | otherwise = Outcome (Notice Failed (body <> [say (Problems count)])) 1
    where
        say = doctorText lang
        count = length (filter isProblem findings)
        body = concatMap (presentFinding lang) findings


presentFinding :: Language -> Finding -> [Text]
presentFinding lang = \case
    DeviceFound peer -> [say (DeviceReady (UUID.toText peer))]
    DeviceBroken path -> [say (DeviceUnreadable (T.pack path)), say DeviceHint]
    ComponentPresent Hushway path -> [say (HushwayFound (T.pack path))]
    ComponentPresent Shittaka path -> [say (ShittakaFound (T.pack path))]
    ComponentAbsent Hushway path -> [say (HushwayMissing (T.pack path)), say HushwayHint]
    ComponentAbsent Shittaka path -> [say (ShittakaMissing (T.pack path)), say ShittakaHint]
    BookAt path -> [say (BookLocation (T.pack path))]
    NoBookHere -> [say BookMissing]
    BookFailed failure -> say BookUnreadable : noticeLines (presentFailure lang plainLabels failure)
    KeysFound -> [say KeysReadable]
    StoreSound -> [say IntegritySound]
    StoreDamaged n -> [say (IntegrityProblems n), say IntegrityHint]
    StoreSuspect warnings ->
        say (IntegrityWarnings (length warnings))
            : map (say . WarningDetail . maintenanceText lang) (concat warnings)
    NoLockLeft -> [say LockFree]
    LockRemains (Just o) ->
        [ say
            (LockLeft (T.show (ownerProcess o)) (UUID.toText (ownerPeer o)) (T.pack (iso8601Show (ownerSince o))))
        , say LockHint
        ]
    LockRemains Nothing -> [say LockUnknown, say LockHint]
    SyncServing -> [say SyncRunning]
    SyncIdle -> [say SyncStopped]
    where
        say = doctorText lang
