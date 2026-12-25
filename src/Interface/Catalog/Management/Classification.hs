{-# LANGUAGE TemplateHaskell #-}

{- | 文言：分析軸と部門（@owl dim@・@owl dept@、設計書 6.24.1・6.24.2）。
文言の正本は @messages/management/classification/@ の JSON 定義。引数は文言の中の名前の順（アルファベット順）。
-}
module Interface.Catalog.Management.Classification
    ( ClassificationText (..)
    , classificationText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/classification"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data ClassificationText
    = DimensionsTitle
    | NoDimensions
    | DimensionHeading Text Text
    | DimensionStoppedOn Text
    | NoValues
    | ColId
    | ColCode
    | ColName
    | ColFrom
    | ColTo
    | ColAccount
    | ColAxis
    | ColRequirement
    | ColValue
    | ColAmount
    | ColLines
    | ColAbove
    | ColOffice
    | ColDepartment
    | ColLine
    | ColBefore
    | ColAfter
    | ColReason
    | RequirementsTitle
    | RequirementRequired
    | RequirementOptional
    | RequirementUnused
    | OfficeWord
    | DepartmentWord
    | Unassigned
    | TotalsHeading Text Text Text Text
    | TotalLine Text
    | NotReconciled
    | ReassignedTitle
    | DepartmentsTitle Text
    | NoDepartments
    | HierarchyFrom Text Text
    | NoHierarchy
    | OutsideHierarchy Text
    | LeafNote
    | RollupNote
    | RestatedNote Text
    | AsOfDateNote
    | IndentText
    deriving stock (Eq, Show)


classificationText :: Language -> ClassificationText -> Text
classificationText lang = \case
    DimensionsTitle -> dimensionsTitle locale
    NoDimensions -> noDimensions locale
    DimensionHeading v0 v1 -> dimensionHeading locale v0 v1
    DimensionStoppedOn v0 -> dimensionStoppedOn locale v0
    NoValues -> noValues locale
    ColId -> colId locale
    ColCode -> colCode locale
    ColName -> colName locale
    ColFrom -> colFrom locale
    ColTo -> colTo locale
    ColAccount -> colAccount locale
    ColAxis -> colAxis locale
    ColRequirement -> colRequirement locale
    ColValue -> colValue locale
    ColAmount -> colAmount locale
    ColLines -> colLines locale
    ColAbove -> colAbove locale
    ColOffice -> colOffice locale
    ColDepartment -> colDepartment locale
    ColLine -> colLine locale
    ColBefore -> colBefore locale
    ColAfter -> colAfter locale
    ColReason -> colReason locale
    RequirementsTitle -> requirementsTitle locale
    RequirementRequired -> requirementRequired locale
    RequirementOptional -> requirementOptional locale
    RequirementUnused -> requirementUnused locale
    OfficeWord -> officeWord locale
    DepartmentWord -> departmentWord locale
    Unassigned -> unassigned locale
    TotalsHeading v0 v1 v2 v3 -> totalsHeading locale v0 v1 v2 v3
    TotalLine v0 -> totalLine locale v0
    NotReconciled -> notReconciled locale
    ReassignedTitle -> reassignedTitle locale
    DepartmentsTitle v0 -> departmentsTitle locale v0
    NoDepartments -> noDepartments locale
    HierarchyFrom v0 v1 -> hierarchyFrom locale v0 v1
    NoHierarchy -> noHierarchy locale
    OutsideHierarchy v0 -> outsideHierarchy locale v0
    LeafNote -> leafNote locale
    RollupNote -> rollupNote locale
    RestatedNote v0 -> restatedNote locale v0
    AsOfDateNote -> asOfDateNote locale
    IndentText -> indentText locale
    where
        locale = localeOf lang
