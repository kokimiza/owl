{-# LANGUAGE TemplateHaskell #-}

-- | 文言：相手方の予定表と、計算との差（正本は @messages/contract/schedule/statement/@）。
module Interface.Catalog.Contract.Schedule.Statement
    ( sayNoStatement
    , sayStatementLine
    , sayStatementWithdrawn
    , sayNoDifference
    , sayCompareNote
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/statement"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayNoStatement :: Language -> Text
sayNoStatement = noStatement . localeOf


sayStatementLine :: Language -> Text -> Text -> Int -> Text -> Text
sayStatementLine = statementLine . localeOf


sayStatementWithdrawn :: Language -> Text -> Text
sayStatementWithdrawn = statementWithdrawn . localeOf


sayNoDifference :: Language -> Text
sayNoDifference = noDifference . localeOf


sayCompareNote :: Language -> Text
sayCompareNote = compareNote . localeOf
