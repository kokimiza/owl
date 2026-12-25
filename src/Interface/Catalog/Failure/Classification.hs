{-# LANGUAGE TemplateHaskell #-}

{- | 文言：分析軸・部門・明細の割当の規則による拒否（11.5、6.24.1・6.24.2）。
文言の正本は @messages/failure/classification/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Classification
    ( classificationExplanation
    , requirementExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Book.Account (AccountError (AxisRequirementUnchanged))
import Domain.Management (ManagementError (..))
import Domain.Shared.Id (displayId)
import Interface.Catalog.Failure (Explanation (..), FailureLabels (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/classification"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | @name@ は拒否した規則の名前（構成子）で、付録 D のコードを引く。固有の文言がなければ 'Nothing'。
classificationExplanation
    :: Language -> FailureLabels -> Text -> ManagementError -> Maybe Explanation
classificationExplanation lang labels name = \case
    BlankDimensionName ->
        explained
            (blankDimensionNameWhat locale, blankDimensionNameWhy locale, blankDimensionNameFix locale)
    DimensionAlreadyInactive i ->
        explained
            ( dimensionAlreadyInactiveWhat locale (displayId i)
            , dimensionAlreadyInactiveWhy locale
            , dimensionAlreadyInactiveFix locale
            )
    BlankDimensionValueCode ->
        explained
            ( blankDimensionValueCodeWhat locale
            , blankDimensionValueCodeWhy locale
            , blankDimensionValueCodeFix locale
            )
    BlankDimensionValueName ->
        explained
            ( blankDimensionValueNameWhat locale
            , blankDimensionValueNameWhy locale
            , blankDimensionValueNameFix locale
            )
    DuplicateDimensionValueCode _ code ->
        explained
            ( duplicateDimensionValueCodeWhat locale (code)
            , duplicateDimensionValueCodeWhy locale
            , duplicateDimensionValueCodeFix locale
            )
    InvalidDimensionValueDates _ ->
        explained
            ( invalidDimensionValueDatesWhat locale
            , invalidDimensionValueDatesWhy locale
            , invalidDimensionValueDatesFix locale
            )
    BlankDepartmentCode ->
        explained
            (blankDepartmentCodeWhat locale, blankDepartmentCodeWhy locale, blankDepartmentCodeFix locale)
    BlankDepartmentName ->
        explained
            (blankDepartmentNameWhat locale, blankDepartmentNameWhy locale, blankDepartmentNameFix locale)
    DuplicateDepartmentCode code ->
        explained
            ( duplicateDepartmentCodeWhat locale (code)
            , duplicateDepartmentCodeWhy locale
            , duplicateDepartmentCodeFix locale
            )
    DepartmentAlreadyClosed i ->
        explained
            ( departmentAlreadyClosedWhat locale (departmentLabel labels i)
            , departmentAlreadyClosedWhy locale
            , departmentAlreadyClosedFix locale
            )
    InvalidDepartmentDates i ->
        explained
            ( invalidDepartmentDatesWhat locale (departmentLabel labels i)
            , invalidDepartmentDatesWhy locale
            , invalidDepartmentDatesFix locale
            )
    HierarchyDuplicateDepartment i ->
        explained
            ( hierarchyDuplicateDepartmentWhat locale (departmentLabel labels i)
            , hierarchyDuplicateDepartmentWhy locale
            , hierarchyDuplicateDepartmentFix locale
            )
    HierarchyCycle i ->
        explained
            ( hierarchyCycleWhat locale (departmentLabel labels i)
            , hierarchyCycleWhy locale
            , hierarchyCycleFix locale
            )
    HierarchyVersionExists on ->
        explained
            ( hierarchyVersionExistsWhat locale (T.show on)
            , hierarchyVersionExistsWhy locale
            , hierarchyVersionExistsFix locale
            )
    ReassignEntryNotPosted i ->
        explained
            ( reassignEntryNotPostedWhat locale (entryLabel labels i)
            , reassignEntryNotPostedWhy locale
            , reassignEntryNotPostedFix locale
            )
    ReassignLineNotFound i n ->
        explained
            ( reassignLineNotFoundWhat locale (entryLabel labels i) (T.show n)
            , reassignLineNotFoundWhy locale
            , reassignLineNotFoundFix locale
            )
    ReassignTagsUnchanged i n ->
        explained
            ( reassignTagsUnchangedWhat locale (entryLabel labels i) (T.show n)
            , reassignTagsUnchangedWhy locale
            , reassignTagsUnchangedFix locale
            )
    InvalidLineTags _ -> explained (invalidLineTagsWhat locale, invalidLineTagsWhy locale, invalidLineTagsFix locale)
    _ -> Nothing
    where
        locale = localeOf lang
        explained = explainedAs name


-- | 科目ごとの軸の要否の拒否。
requirementExplanation :: Language -> FailureLabels -> Text -> AccountError -> Maybe Explanation
requirementExplanation lang labels name = \case
    AxisRequirementUnchanged account _ ->
        explainedAs
            name
            ( axisRequirementUnchangedWhat locale (accountLabel labels account)
            , axisRequirementUnchangedWhy locale
            , axisRequirementUnchangedFix locale
            )
    _ -> Nothing
    where
        locale = localeOf lang


explainedAs :: Text -> (Text, Text, Text) -> Maybe Explanation
explainedAs name (what, why, fix) = (\(code, _) -> Explanation code what why fix) <$> findRuleCode name
