{-# LANGUAGE TemplateHaskell #-}

{- | 文言：当期訂正と再開訂正の区別（FR-COR-013、設計書 6.17.6 K11）。
文言の正本は @messages/journal/correction/@ の JSON 定義。
-}
module Interface.Catalog.Journal.Correction
    ( CorrectionText (..)
    , correctionText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/journal/correction"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数は、文の中に出る順
data CorrectionText
    = OpenPeriodText
    | -- | 期間
      LaterPeriodText Text
    | -- | 締め・理由
      AfterReopeningText Text Text
    deriving stock (Eq, Show)


correctionText :: Language -> CorrectionText -> Text
correctionText lang = \case
    OpenPeriodText -> openPeriod locale
    LaterPeriodText a -> laterPeriod locale a
    AfterReopeningText a b -> afterReopening locale a b
    where
        locale = localeOf lang
