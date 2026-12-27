{-# LANGUAGE TemplateHaskell #-}

{- | 文言：消費税の計算方式の評価（FR-TXP-003、設計書 11.5）。
文言の正本は @messages/taxpayer/method/@ の JSON 定義。
-}
module Interface.Catalog.Taxpayer.Method
    ( Verdict (..)
    , verdictText
    , notAuthorityText
    , foodSalesText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/taxpayer/method"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data Verdict = VerdictEligible | VerdictNotEligible | VerdictNeedsReview | VerdictUnknown
    deriving stock (Bounded, Enum, Eq, Show)


verdictText :: Language -> Verdict -> Text
verdictText lang = \case
    VerdictEligible -> eligible (localeOf lang)
    VerdictNotEligible -> notEligible (localeOf lang)
    VerdictNeedsReview -> needsReview (localeOf lang)
    VerdictUnknown -> unknown (localeOf lang)


notAuthorityText :: Language -> Text
notAuthorityText lang = note (localeOf lang)


-- | 飲食料品の売上げの特例の説明（対象の最初の日・最後の日）。
foodSalesText :: Language -> Day -> Day -> Text
foodSalesText lang from until' = foodSales (localeOf lang) (T.show from) (T.show until')
