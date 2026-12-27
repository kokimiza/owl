{-# LANGUAGE MultiWayIf #-}

-- | 確定した報告の状態・イベントと、その反映（設計書 6.12）。
module Domain.Reporting.State
    ( finalizedEdition
    , FinalizedReport (..)
    , finalizedId
    , finalizedKind
    , finalizedStatement
    , finalizedSpec
    , finalizedSeal
    , approvedOn
    , issuances
    , ReportState (..)
    , emptyReports
    , findReport
    , allReports
    , ReportEvent (..)
    , applyEvent
    , replaced
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Reporting.Digest (ReportSeal)
import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.Statement


finalizedEdition :: FinalizedReport -> ReportEdition
finalizedEdition = savedEdition


data FinalizedReport = FinalizedReport {
    savedId :: !ReportId
    , savedSpec :: !ReportSpec
    , savedStatement :: !Statement
    , savedEdition :: !ReportEdition
    , savedSeal :: !ReportSeal
    , approvalDate :: !(Maybe Day)
    , deliveries :: !(Set Issuance)
    }
    deriving stock (Data, Eq, Generic, Show)


finalizedId :: FinalizedReport -> ReportId
finalizedId = savedId


finalizedKind :: FinalizedReport -> ReportKind
finalizedKind = reportKind . finalizedSpec


finalizedStatement :: FinalizedReport -> Statement
finalizedStatement = savedStatement


finalizedSpec :: FinalizedReport -> ReportSpec
finalizedSpec = savedSpec


finalizedSeal :: FinalizedReport -> ReportSeal
finalizedSeal = savedSeal


approvedOn :: FinalizedReport -> Maybe Day
approvedOn = approvalDate


-- | 交付した日の順。
issuances :: FinalizedReport -> [Issuance]
issuances = Set.toAscList . deliveries


newtype ReportState = ReportState (Map ReportId FinalizedReport)
    deriving stock (Data, Eq, Generic, Show)


emptyReports :: ReportState
emptyReports = ReportState Map.empty


findReport :: ReportId -> ReportState -> Maybe FinalizedReport
findReport i (ReportState reports) = Map.lookup i reports


allReports :: ReportState -> [FinalizedReport]
allReports (ReportState reports) = Map.elems reports


data ReportEvent
    = ReportFinalized FinalizedReport
    | ReportApproved ReportId Day
    | ReportIssued ReportId Issuance
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: ReportState -> ReportEvent -> ReportState
applyEvent (ReportState reports) event = ReportState $ case event of
    ReportFinalized saved -> Map.insert (finalizedId saved) saved reports
    ReportApproved i date -> Map.adjust (\saved -> saved {approvalDate = Just date}) i reports
    ReportIssued i delivery -> Map.adjust (\saved -> saved {deliveries = Set.insert delivery (deliveries saved)}) i reports


replaced :: ReportId -> ReportState -> Bool
replaced target = any pointsTo . allReports
    where
        pointsTo saved = case reportLineage (finalizedEdition saved) of
            Replaces i _ -> i == target
            _ -> False
