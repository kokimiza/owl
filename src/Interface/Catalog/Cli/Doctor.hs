{-# LANGUAGE TemplateHaskell #-}

{- | 文言：環境の診断（@owl doctor@）。
文言の正本は @messages/cli/doctor/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Doctor
    ( DoctorText (..)
    , doctorText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/doctor"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data DoctorText
    = DeviceReady Text
    | DeviceUnreadable Text
    | DeviceHint
    | HushwayFound Text
    | HushwayMissing Text
    | HushwayHint
    | ShittakaFound Text
    | ShittakaMissing Text
    | ShittakaHint
    | BookLocation Text
    | BookMissing
    | BookUnreadable
    | KeysReadable
    | IntegritySound
    | IntegrityProblems Int
    | IntegrityHint
    | IntegrityWarnings Int
    | WarningDetail Text
    | LockFree
    | -- | プロセス・端末・時刻
      LockLeft Text Text Text
    | LockUnknown
    | LockHint
    | SyncRunning
    | SyncStopped
    | Healthy
    | Problems Int
    deriving stock (Eq, Show)


doctorText :: Language -> DoctorText -> Text
doctorText lang = \case
    DeviceReady peer -> deviceReady locale peer
    DeviceUnreadable path -> deviceUnreadable locale path
    DeviceHint -> deviceHint locale
    HushwayFound path -> hushwayFound locale path
    HushwayMissing path -> hushwayMissing locale path
    HushwayHint -> hushwayHint locale
    ShittakaFound path -> shittakaFound locale path
    ShittakaMissing path -> shittakaMissing locale path
    ShittakaHint -> shittakaHint locale
    BookLocation path -> bookAt locale path
    BookMissing -> bookMissing locale
    BookUnreadable -> bookUnreadable locale
    KeysReadable -> keysReadable locale
    IntegritySound -> integritySound locale
    IntegrityProblems n -> integrityProblems locale n
    IntegrityHint -> integrityHint locale
    IntegrityWarnings n -> integrityWarnings locale n
    WarningDetail text -> warningDetail locale text
    LockFree -> lockFree locale
    -- 生成された関数の引数は名前の順（peer・process・since）
    LockLeft process peer since -> lockLeft locale peer process since
    LockUnknown -> lockUnknown locale
    LockHint -> lockHint locale
    SyncRunning -> syncRunning locale
    SyncStopped -> syncStopped locale
    Healthy -> healthy locale
    Problems n -> problems locale n
    where
        locale = localeOf lang
