-- | Management のテストに共通の材料。
module Domain.Management.Fixture
    ( dimId
    , valA
    , valB
    , deptRoot
    , deptLeaf
    , deptLeaf2
    , office1
    , recId
    , offices
    , ctxM
    , runM
    , baseCommands
    , baseState
    , tagsA
    , taggedLine
    , postedTagged
    , range2027
    , isLeft'
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Map.Strict qualified as Map

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Tags
import Domain.Master.JournalTemplate (emptyJournalTemplates)
import Domain.Master.Office (OfficeAddress (..), OfficeId, OfficeInput (..), emptyOffices)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Master.Office qualified as Office


dimId :: DimensionId
dimId = mkId 700001


valA, valB :: DimensionValueId
valA = mkId 700011
valB = mkId 700012


deptRoot, deptLeaf, deptLeaf2 :: DepartmentId
deptRoot = mkId 700101
deptLeaf = mkId 700102
deptLeaf2 = mkId 700103


office1 :: OfficeId
office1 = mkId 700201


recId :: RecurringId
recId = mkId 700301


offices :: Office.OfficeState
offices =
    foldl'
        Office.applyEvent
        emptyOffices
        [ Office.OfficeRegistered
            office1
            (OfficeInput "大阪支店" (OfficeAddress Nothing ("大阪市" :| [])) (day 2026 4 1))
            True
        ]


ctxM :: LedgerState -> ManagementContext
ctxM ledger =
    ManagementContext {
        managementOffices = offices
        , managementLedger = ledger
        , managementTemplates = emptyJournalTemplates
        , managementPeriodOf = findPeriodOf ctx
        , managementOccasion = Recording
        , hasSeenTemplate = const True
        }


runM :: LedgerState -> [ManagementCommand] -> ManagementState
runM ledger = foldl' step emptyManagement
    where
        step state cmd =
            either
                (error . ("management fixture rejected: " <>) . show)
                (foldl' applyEvent state)
                (decide (ctxM ledger) cmd state)


baseCommands :: [ManagementCommand]
baseCommands =
    [ RegisterDimension dimId "製品"
    , AddDimensionValue dimId (DimensionValue valA "A" "製品A" (day 2026 4 1) Nothing)
    , AddDimensionValue dimId (DimensionValue valB "B" "製品B" (day 2027 4 1) Nothing)
    , RegisterDepartment deptRoot (DepartmentInput "HQ" "営業本部" (day 2026 4 1))
    , RegisterDepartment deptLeaf (DepartmentInput "D1" "第一営業部" (day 2026 4 1))
    , RegisterDepartment deptLeaf2 (DepartmentInput "D2" "第二営業部" (day 2026 4 1))
    , AdoptHierarchyVersion
        (day 2026 4 1)
        [(deptRoot, Nothing), (deptLeaf, Just deptRoot), (deptLeaf2, Just deptRoot)]
        why
    ]


baseState :: ManagementState
baseState = runM emptyLedger baseCommands


tagsA :: LineTags
tagsA = LineTags (Just office1) (Just deptLeaf) (Map.singleton dimId valA) Nothing


taggedLine :: AccountId -> Side -> Integer -> LineTags -> LineInput
taggedLine a s n t = (line a s n) {liTags = t}


postedTagged :: LedgerState
postedTagged =
    givenWith
        (ctxWithManagement baseState offices stdChart)
        [ CreateDraft
            (eid 1)
            ( draft
                (day 2027 2 10)
                "売上"
                [taggedLine bank Debit 1000 tagsA, taggedLine sales Credit 1000 tagsA]
            )
        , Post (eid 1) []
        , CreateDraft
            (eid 2)
            (draft (day 2027 2 11) "未割当" [line bank Debit 500, line sales Credit 500])
        , Post (eid 2) []
        ]


range2027 :: DateRange
range2027 = assured (mkDateRange (day 2027 1 1) (day 2027 12 31))


isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False
