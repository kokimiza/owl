{- | 書き出し（@owl export all@）の集約の中に現れる記録の型と欄の分類（設計書 10.4、FR-EXP-001）。

型は 'Data' の型名、欄は記録の欄名（欄名のない構成子は構成子名）。表にない型と欄は書き出さず、未分類として欠落に示す
（新しい型や欄は、出すか伏せるかを決めるまで出ない）。集約から辿れる型と欄がすべて載っていることは、型を辿るテストで確かめる。
-}
module Query.Export.Classification
    ( FieldExport (..)
    , recordClassification
    )
where

import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map

import Query.Export.Classification.Actor
import Query.Export.Classification.Compliance
import Query.Export.Classification.Contract
import Query.Export.Classification.Evidence
import Query.Export.Classification.Field
import Query.Export.Classification.Judgement
import Query.Export.Classification.Ledger
import Query.Export.Classification.Management
import Query.Export.Classification.Shared
import Query.Export.Classification.Tax


recordClassification :: Map String (Map String FieldExport)
recordClassification =
    Map.fromList $
        concat
            [ actorFields
            , ledgerFields
            , contractFields
            , judgementFields
            , evidenceFields
            , complianceFields
            , taxFields
            , managementFields
            , sharedFields
            ]
