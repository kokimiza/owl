-- | 管理会計の Tx。
module Support.History.Management
    ( managementSteps
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)

import Data.Map.Strict qualified as Map

import Domain.Book
    ( BookCommand (DraftRecurrence, DraftScheduledReversal, WriteAccount, WriteJournal, WriteManagement)
    , bookChart
    )
import Domain.Book.Account (Side (..))
import Domain.Management.Tags
    ( Axis (..)
    , AxisRequirement (..)
    , LineTags (..)
    , Occurrence (..)
    , emptyLineTags
    )
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Support.History.Recorder

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal
import Domain.Management qualified as Management
import Domain.Master.JournalTemplate qualified as JournalTemplate


managementSteps :: Recorder -> IO ()
managementSteps r = do
    -- 管理会計：分析軸・部門・階層・定期取引・逆仕訳の予定・再分類（全イベント）
    managementReason <- reasonOf "管理会計の設定"
    let
        dimension = mkId 9101
        dimensionValue = mkId 9102
        departmentRoot = mkId 9103
        departmentLeaf = mkId 9104
        recurring = mkId 9105
        accountOf code state =
            maybe
                (error ("history account " <> show code))
                Account.accountId
                (Account.findAccountByCode code (bookChart state))
        positive n = either (error . show) id (mkPositive (Money JPY n))
        managementLine state code side amount tags =
            Journal.LineInput
                (accountOf code state)
                Nothing
                side
                (positive amount)
                Nothing
                Nothing
                Nothing
                Nothing
                tags
    inBook r "set axis requirement" \state ->
        pure
            ( WriteAccount
                ( Account.SetAxisRequirement
                    (accountOf "4001" state)
                    DepartmentAxis
                    AxisRequired
                    managementReason
                )
                :| []
            )
    inBook r "register dimension" \_ ->
        pure (WriteManagement (Management.RegisterDimension dimension "製品") :| [])
    inBook r "add dimension value" \_ ->
        pure
            ( WriteManagement
                ( Management.AddDimensionValue
                    dimension
                    (Management.DimensionValue dimensionValue "A" "製品A" (fromGregorian 2027 1 1) Nothing)
                )
                :| []
            )
    inBook r "change dimension value" \_ ->
        pure
            ( WriteManagement
                ( Management.ChangeDimensionValue
                    dimension
                    (Management.DimensionValue dimensionValue "A" "製品A改" (fromGregorian 2027 1 1) Nothing)
                    managementReason
                )
                :| []
            )
    inBook r "register departments" \_ ->
        pure
            ( WriteManagement
                ( Management.RegisterDepartment
                    departmentRoot
                    (Management.DepartmentInput "HQ" "営業本部" (fromGregorian 2027 1 1))
                )
                :| [ WriteManagement
                        ( Management.RegisterDepartment
                            departmentLeaf
                            (Management.DepartmentInput "D1" "第一営業部" (fromGregorian 2027 1 1))
                        )
                   ]
            )
    inBook r "adopt hierarchy" \_ ->
        pure
            ( WriteManagement
                ( Management.AdoptHierarchyVersion
                    (fromGregorian 2027 1 1)
                    [(departmentRoot, Nothing), (departmentLeaf, Just departmentRoot)]
                    managementReason
                )
                :| []
            )
    inBook r "register recurring" \state ->
        pure
            ( WriteManagement
                ( Management.RegisterRecurring
                    recurring
                    Management.RecurringInput {
                        Management.riDescription = "家賃"
                        , Management.riTemplate =
                            Right
                                ( JournalTemplate.TemplateLine (accountOf "5110" state) Nothing Nothing Debit (Just (positive 100000))
                                    :| [ JournalTemplate.TemplateLine
                                            (accountOf "1012" state)
                                            Nothing
                                            Nothing
                                            Credit
                                            (Just (positive 100000))
                                       ]
                                )
                        , Management.riSchedule = Management.Monthly Management.EndOfMonth
                        , Management.riAmounts = []
                        , Management.riStartsOn = fromGregorian 2027 2 1
                        , Management.riEndsOn = Just (fromGregorian 2027 12 31)
                        , Management.riContract = Nothing
                        }
                )
                :| []
            )
    inBook r "change recurring amount" \_ ->
        pure
            ( WriteManagement
                ( Management.ChangeRecurringAmount
                    recurring
                    (fromGregorian 2027 4 1)
                    [(1, positive 110000), (2, positive 110000)]
                    managementReason
                )
                :| []
            )
    inBook r "draft recurrence" \_ ->
        pure (DraftRecurrence (mkId 9110) (Occurrence recurring (fromGregorian 2027 2 28)) [] :| [])
    inBook r "post tagged journal" \state ->
        let
            tags = LineTags Nothing (Just departmentLeaf) (Map.singleton dimension dimensionValue) Nothing
            draft =
                Journal.DraftInput
                    Journal.Regular
                    (fromGregorian 2027 2 10)
                    "管理会計の売上"
                    [ managementLine state "1012" Debit 5000 tags
                    , managementLine state "4001" Credit 5000 tags
                    ]
                    (Journal.Manual managementReason)
                    Nothing
                    Nothing
        in
            pure
                ( WriteJournal (Journal.CreateDraft (mkId 9111) draft)
                    :| [WriteJournal (Journal.Post (mkId 9111) [])]
                )
    inBook r "reassign line tags" \_ ->
        pure
            ( WriteManagement
                ( Management.ReassignLineTags
                    (mkId 9111)
                    2
                    (LineTags Nothing (Just departmentLeaf) Map.empty Nothing)
                    managementReason
                )
                :| []
            )
    inBook r "post accrual with reversal plan" \state ->
        let
            draft =
                Journal.DraftInput
                    Journal.Regular
                    (fromGregorian 2027 3 31)
                    "未払費用の見越"
                    [ managementLine state "5110" Debit 30000 emptyLineTags
                    , managementLine state "2012" Credit 30000 emptyLineTags
                    ]
                    (Journal.Manual managementReason)
                    Nothing
                    (Just (Journal.ReversalPlan (fromGregorian 2027 4 1)))
        in
            pure
                ( WriteJournal (Journal.CreateDraft (mkId 9112) draft)
                    :| [WriteJournal (Journal.Post (mkId 9112) [])]
                )
    inBook r "draft scheduled reversal" \_ ->
        pure (DraftScheduledReversal (mkId 9113) (mkId 9112) (fromGregorian 2027 4 1) :| [])
    inBook r "reverse accrual withdraws plan" \_ ->
        pure
            ( WriteJournal
                (Journal.Reverse (mkId 9112) (mkId 9114) (fromGregorian 2027 4 2) managementReason)
                :| []
            )
    inBook r "stop recurring" \_ ->
        pure
            ( WriteManagement (Management.StopRecurring recurring (fromGregorian 2027 11 1) managementReason)
                :| []
            )
    inBook r "close department" \_ ->
        pure
            ( WriteManagement
                (Management.CloseDepartment departmentLeaf (fromGregorian 2027 12 31) managementReason)
                :| []
            )
    inBook r "deactivate dimension" \_ ->
        pure (WriteManagement (Management.DeactivateDimension dimension managementReason) :| [])
