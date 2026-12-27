{-# LANGUAGE TemplateHaskell #-}

-- | 文言：帳簿の検証の名前（設計書 10.5）（正本は @messages/cli/listing/check/@）。
module Interface.Catalog.Cli.Listing.Check
    ( CheckText (..)
    , checkText
    , checkName
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/listing/check"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 列の見出し・項目の名前・値の言葉・知らせ。
data CheckText
    = CheckInt01
    | CheckInt02
    | CheckInt03
    | CheckInt04
    | CheckInt06
    | CheckInt07
    | CheckInt08
    | CheckJnl01
    | CheckObs01
    | CheckObs02
    | CheckEvt01
    | CheckDec01
    | CheckDec02
    | CheckRec01
    | CheckRec02
    | CheckRec03
    | CheckRec04
    | CheckAst01
    | CheckPol01
    | CheckPol02
    | CheckOpn01
    | CheckChg01
    | CheckChg02
    | CheckRpt01
    | CheckRpt02
    | CheckPrs05
    | CheckTxp02
    | CheckTax01
    | CheckJnl02
    | CheckObs03
    | CheckObs04
    | CheckSch01
    | CheckRcr01
    | CheckCtr01
    | CheckMst05
    | CheckMst06
    | CheckMst01
    | CheckMst02
    | CheckMst03
    | CheckMst04
    | CheckEvd01
    | CheckEvd02
    | CheckEvd03
    | CheckEvd04
    | CheckEvd05
    deriving stock (Eq, Show)


checkText :: Language -> CheckText -> Text
checkText lang = \case
    CheckInt01 -> cellCheckInt01 locale
    CheckInt02 -> cellCheckInt02 locale
    CheckInt03 -> cellCheckInt03 locale
    CheckInt04 -> cellCheckInt04 locale
    CheckInt06 -> cellCheckInt06 locale
    CheckInt07 -> cellCheckInt07 locale
    CheckInt08 -> cellCheckInt08 locale
    CheckJnl01 -> cellCheckJnl01 locale
    CheckObs01 -> cellCheckObs01 locale
    CheckObs02 -> cellCheckObs02 locale
    CheckEvt01 -> cellCheckEvt01 locale
    CheckDec01 -> cellCheckDec01 locale
    CheckDec02 -> cellCheckDec02 locale
    CheckRec01 -> cellCheckRec01 locale
    CheckRec02 -> cellCheckRec02 locale
    CheckRec03 -> cellCheckRec03 locale
    CheckRec04 -> cellCheckRec04 locale
    CheckAst01 -> cellCheckAst01 locale
    CheckPol01 -> cellCheckPol01 locale
    CheckPol02 -> cellCheckPol02 locale
    CheckOpn01 -> cellCheckOpn01 locale
    CheckChg01 -> cellCheckChg01 locale
    CheckChg02 -> cellCheckChg02 locale
    CheckRpt01 -> cellCheckRpt01 locale
    CheckRpt02 -> cellCheckRpt02 locale
    CheckPrs05 -> cellCheckPrs05 locale
    CheckTxp02 -> cellCheckTxp02 locale
    CheckTax01 -> cellCheckTax01 locale
    CheckJnl02 -> cellCheckJnl02 locale
    CheckObs03 -> cellCheckObs03 locale
    CheckObs04 -> cellCheckObs04 locale
    CheckSch01 -> cellCheckSch01 locale
    CheckRcr01 -> cellCheckRcr01 locale
    CheckCtr01 -> cellCheckCtr01 locale
    CheckMst05 -> cellCheckMst05 locale
    CheckMst06 -> cellCheckMst06 locale
    CheckMst01 -> cellCheckMst01 locale
    CheckMst02 -> cellCheckMst02 locale
    CheckMst03 -> cellCheckMst03 locale
    CheckMst04 -> cellCheckMst04 locale
    CheckEvd01 -> cellCheckEvd01 locale
    CheckEvd02 -> cellCheckEvd02 locale
    CheckEvd03 -> cellCheckEvd03 locale
    CheckEvd04 -> cellCheckEvd04 locale
    CheckEvd05 -> cellCheckEvd05 locale
    where
        locale = localeOf lang


-- | 帳簿の検証の名前（設計書 10.5）。知らない検証なら 'Nothing'。
checkName :: Text -> Maybe CheckText
checkName = (`lookup` names)
    where
        names =
            [ ("CHK-INT-01", CheckInt01)
            , ("CHK-INT-02", CheckInt02)
            , ("CHK-INT-03", CheckInt03)
            , ("CHK-INT-04", CheckInt04)
            , ("CHK-INT-06", CheckInt06)
            , ("CHK-INT-07", CheckInt07)
            , ("CHK-INT-08", CheckInt08)
            , ("CHK-JNL-01", CheckJnl01)
            , ("CHK-OBS-01", CheckObs01)
            , ("CHK-OBS-02", CheckObs02)
            , ("CHK-EVT-01", CheckEvt01)
            , ("CHK-DEC-01", CheckDec01)
            , ("CHK-DEC-02", CheckDec02)
            , ("CHK-REC-01", CheckRec01)
            , ("CHK-REC-02", CheckRec02)
            , ("CHK-REC-03", CheckRec03)
            , ("CHK-REC-04", CheckRec04)
            , ("CHK-AST-01", CheckAst01)
            , ("CHK-POL-01", CheckPol01)
            , ("CHK-POL-02", CheckPol02)
            , ("CHK-OPN-01", CheckOpn01)
            , ("CHK-CHG-01", CheckChg01)
            , ("CHK-CHG-02", CheckChg02)
            , ("CHK-RPT-01", CheckRpt01)
            , ("CHK-RPT-02", CheckRpt02)
            , ("CHK-PRS-05", CheckPrs05)
            , ("CHK-TXP-02", CheckTxp02)
            , ("CHK-TAX-01", CheckTax01)
            , ("CHK-JNL-02", CheckJnl02)
            , ("CHK-OBS-03", CheckObs03)
            , ("CHK-OBS-04", CheckObs04)
            , ("CHK-SCH-01", CheckSch01)
            , ("CHK-RCR-01", CheckRcr01)
            , ("CHK-CTR-01", CheckCtr01)
            , ("CHK-MST-05", CheckMst05)
            , ("CHK-MST-06", CheckMst06)
            , ("CHK-MST-01", CheckMst01)
            , ("CHK-MST-02", CheckMst02)
            , ("CHK-MST-03", CheckMst03)
            , ("CHK-MST-04", CheckMst04)
            , ("CHK-EVD-01", CheckEvd01)
            , ("CHK-EVD-02", CheckEvd02)
            , ("CHK-EVD-03", CheckEvd03)
            , ("CHK-EVD-04", CheckEvd04)
            , ("CHK-EVD-05", CheckEvd05)
            ]
