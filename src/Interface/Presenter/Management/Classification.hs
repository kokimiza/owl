-- | プレゼンター：分析軸と部門（@owl dim@・@owl dept@、設計書 6.24.1・6.24.2）。
module Interface.Presenter.Management.Classification
    ( presentDimensions
    , presentDimensionTotals
    , presentDepartments
    , presentDepartmentTotals
    , presentOfficeDepartmentTotals
    )
where

import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayDepartmentIn
    , displayDimensionIn
    , displayDimensionValueIn
    , displayLineIn
    , displayOfficeIn
    )
import Domain.Book.Account
    ( AccountId
    , Side (..)
    , accountId
    , axisRequirements
    , deriveNormalSide
    , findAccount
    , findAllAccounts
    )
import Domain.Book.State (BookState, bookChart, bookLedger, bookManagement, bookOffices)
import Domain.Management
import Domain.Management.Tags
import Domain.Master.Office (OfficeId, findOffice, officeContent, officeName)
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Failure (FailureLabels (..), listSeparator)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Classification
import Interface.Catalog.Token (spaceSeparator)
import Interface.Presenter.Failure (labelsFor)
import Interface.Presenter.Table (renderTable)
import Query.DimensionView


-- | 分析軸とその値、続けて科目ごとの要否。
presentDimensions :: Language -> BookState -> [Text]
presentDimensions lang state =
    ( if null dimensions
        then [say NoDimensions]
        else say DimensionsTitle : concatMap dimensionLines dimensions
    )
        <> (if null requirements then [] else T.empty : say RequirementsTitle : requirementTable)
    where
        say = classificationText lang
        management = bookManagement state
        dimensions = findAllDimensions management
        dimensionLines d =
            [T.empty, say (DimensionHeading (displayDimensionIn management (dimensionId d)) (dimensionName d))]
                <> [say (DimensionStoppedOn (reasonToText reason)) | DimensionInactive reason <- [dimensionStatus d]]
                <> case sortOn valueCode (Map.elems (dimensionValues d)) of
                    [] -> [say NoValues]
                    values ->
                        renderTable
                            (map say [ColId, ColCode, ColName, ColFrom, ColTo])
                            [ [ displayDimensionValueIn management (valueId v)
                              , valueCode v
                              , valueName v
                              , T.show (validFrom v)
                              , foldMap T.show (validTo v)
                              ]
                            | v <- values
                            ]
        requirements =
            [ [ accountLabel (labelsFor state) (accountId a)
              , axisName lang state axis
              , say (requirementWord requirement)
              ]
            | a <- findAllAccounts (bookChart state)
            , (axis, requirement) <- Map.toList (axisRequirements a)
            ]
        requirementTable = renderTable (map say [ColAccount, ColAxis, ColRequirement]) requirements
        requirementWord = \case
            AxisRequired -> RequirementRequired
            AxisOptional -> RequirementOptional
            AxisNotUsed -> RequirementUnused


axisName :: Language -> BookState -> Axis -> Text
axisName lang state = \case
    OfficeAxis -> classificationText lang OfficeWord
    DepartmentAxis -> classificationText lang DepartmentWord
    CustomAxis i -> maybe (displayDimensionIn management i) dimensionName (findDimension i management)
    where
        management = bookManagement state


-- | ある科目の、軸の値ごとの金額と、確定した後に変えた割当。
presentDimensionTotals :: Language -> BookState -> AccountId -> DateRange -> DimensionView -> [Text]
presentDimensionTotals lang state account range view
    | not (dvReconciles view) = [say NotReconciled]
    | otherwise =
        totalsHeading lang state account range (axisName lang state (dvAxis view))
            : renderTable
                (map say [ColValue, ColAmount, ColLines])
                [ [keyName key, amountOf state account amount, T.show (length sources)]
                | (key, amount, sources) <- dvRows view
                ]
                <> [say (TotalLine (amountOf state account (dvTotal view)))]
                <> ( if null reassigned
                        then []
                        else
                            [T.empty, say ReassignedTitle]
                                <> renderTable (map say [ColLine, ColBefore, ColAfter, ColReason]) reassigned
                   )
    where
        say = classificationText lang
        keyName = \case
            UnassignedKey -> say Unassigned
            OfficeKey i -> officeLabel state i
            DepartmentKey i -> departmentLabel (labelsFor state) i
            CustomKey d v -> valueLabel d v
        counted = [i | (_, _, sources) <- dvRows view, i <- sources]
        reassigned =
            [ [displayLineIn (bookLedger state) line, before, after, reasonToText (tagReason change)]
            | change <- dvHistory view
            , let
                line = LineId (tagEntry change) (tagLine change)
                before = assigned (tagBefore change)
                after = assigned (tagAfter change)
            , line `elem` counted
            , before /= after
            ]
        assigned tags = keyName (axisKeyOf (dvAxis view) tags)
        valueLabel d v =
            maybe
                (displayDimensionValueIn (bookManagement state) v)
                (\found -> valueCode found <> spaceSeparator <> valueName found)
                (findDimension d (bookManagement state) >>= Map.lookup v . dimensionValues)


-- | ある日の部門と階層。上の部門から順に、字下げで上下を示す。
presentDepartments :: Language -> BookState -> Day -> [Text]
presentDepartments lang state day
    | null (findAllDepartments management) = [say NoDepartments]
    | otherwise =
        [say (DepartmentsTitle (T.show day)), standing]
            <> renderTable
                (map say [ColId, ColName, ColFrom, ColTo])
                [ [ displayDepartmentIn management i
                  , T.replicate depth (say IndentText) <> departmentLabel (labelsFor state) i
                  , foldMap (T.show . departmentOpenedOn . departmentContent) found
                  , foldMap T.show (found >>= departmentClosedOn)
                  ]
                | (depth, i) <- ordered
                , let
                    found = findDepartment i management
                ]
            <> [ say
                    (OutsideHierarchy (T.intercalate listSeparator (map (departmentLabel (labelsFor state)) outside)))
               | not (null outside)
               ]
            <> [say LeafNote | isJust version]
    where
        say = classificationText lang
        management = bookManagement state
        version = hierarchyAt day management
        standing =
            maybe
                (say NoHierarchy)
                (\v -> say (HierarchyFrom (T.show (hierarchyEffectiveFrom v)) (reasonToText (hierarchyReason v))))
                version
        everyone = byCode (map departmentId (findAllDepartments management))
        parents = foldMap hierarchyParents version
        outside = [i | isJust version, i <- everyone, Map.notMember i parents]
        ordered
            | isJust version = under 0 Nothing
            | otherwise = map (0 :: Int,) everyone
        under depth parent =
            concat
                [(depth, i) : under (depth + 1) (Just i) | i <- everyone, Map.lookup i parents == Just parent]
        byCode = sortOn (fmap (departmentCode . departmentContent) . (`findDepartment` management))


-- | ある科目の、部門ごとの金額。上の部門は、下の部門の金額を含む。
presentDepartmentTotals
    :: Language -> BookState -> AccountId -> DateRange -> DepartmentView -> [Text]
presentDepartmentTotals lang state account range view
    | not (deptReconciles view) = [say NotReconciled]
    | otherwise =
        totalsHeading lang state account range (say DepartmentWord)
            : renderTable
                (map say [ColDepartment, ColAmount])
                [ [departmentOrUnassigned lang state department, amountOf state account amount]
                | (department, amount) <- deptRollupRows view
                ]
                <> [ say (TotalLine (amountOf state account (deptTotal view)))
                   , say RollupNote
                   , maybe (say AsOfDateNote) (say . RestatedNote . T.show) (deptRestated view)
                   ]
    where
        say = classificationText lang


-- | ある科目の、拠点と部門の組ごとの金額。
presentOfficeDepartmentTotals
    :: Language
    -> BookState
    -> AccountId
    -> DateRange
    -> OfficeDepartmentView
    -> [Text]
presentOfficeDepartmentTotals lang state account range view
    | not (odReconciles view) = [say NotReconciled]
    | otherwise =
        totalsHeading
            lang
            state
            account
            range
            (T.intercalate listSeparator [say OfficeWord, say DepartmentWord])
            : renderTable
                (map say [ColOffice, ColDepartment, ColAmount])
                [ [ maybe (say Unassigned) (officeLabel state) office
                  , departmentOrUnassigned lang state department
                  , amountOf state account amount
                  ]
                | ((office, department), amount) <- odRows view
                ]
                <> [say (TotalLine (amountOf state account (odTotal view)))]
    where
        say = classificationText lang


totalsHeading :: Language -> BookState -> AccountId -> DateRange -> Text -> Text
totalsHeading lang state account range axis =
    classificationText lang $
        TotalsHeading
            (accountLabel (labelsFor state) account)
            axis
            (T.show (rangeStart range))
            (T.show (rangeEnd range))


departmentOrUnassigned :: Language -> BookState -> Maybe DepartmentId -> Text
departmentOrUnassigned lang state = maybe (classificationText lang Unassigned) (departmentLabel (labelsFor state))


officeLabel :: BookState -> OfficeId -> Text
officeLabel state i =
    displayOfficeIn (bookOffices state) i
        <> foldMap ((spaceSeparator <>) . officeName . officeContent) (findOffice i (bookOffices state))


-- | 科目の通常の側を正とした金額（収益や負債も、増えれば正になる）。
amountOf :: BookState -> AccountId -> Integer -> Text
amountOf state account amount =
    groupDigits $ case deriveNormalSide <$> findAccount account (bookChart state) of
        Just Credit -> negate amount
        _ -> amount
