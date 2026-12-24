{-# LANGUAGE TemplateHaskell #-}

{- | 文言：サインインと承認の画面（設計書 11.7.4）。
文言の正本は @messages/actor/phone/@ の JSON 定義。
-}
module Interface.Catalog.Actor.Phone
    ( PhoneText (..)
    , phoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/actor/phone"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data PhoneText
    = SaySignInTitle
    | SayApprovalTitle
    | SaySignInAs Text
    | SayApproving Text
    | SayDisclosure
    | SayPreparing
    | SayScan
    | SayNearby
    | SayConnected
    | SayCancel
    | SaySignedIn Text Text
    | SaySignedOut
    | SayNotSignedIn
    | SayExpired
    | SayNoDefault
    | SayUntil Text Text
    deriving stock (Eq, Show)


phoneText :: Language -> PhoneText -> Text
phoneText lang = \case
    SaySignInTitle -> signInTitle locale
    SayApprovalTitle -> approvalTitle locale
    SaySignInAs name -> signInAs locale name
    SayApproving events -> approving locale events
    SayDisclosure -> disclosure locale
    SayPreparing -> preparing locale
    SayScan -> scan locale
    SayNearby -> nearby locale
    SayConnected -> connected locale
    SayCancel -> cancel locale
    SaySignedIn expires name -> signedIn locale expires name
    SaySignedOut -> signedOut locale
    SayNotSignedIn -> notSignedIn locale
    SayExpired -> expired locale
    SayNoDefault -> noDefault locale
    SayUntil subject time -> validUntil locale subject time
    where
        locale = localeOf lang
