{-# LANGUAGE MultiWayIf #-}

-- | 報告の版：由来・表題・交付（設計書 6.12、6.17.8）。
module Domain.Reporting.Edition
    ( IssueChannel (..)
    , Issuance (..)
    , ReportLineage (..)
    , ReportEdition (..)
    , originalEdition
    , amendedTarget
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Decision (DecisionId)
import Domain.Reporting.Error
import Domain.Reporting.Statement
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)


data IssueChannel = Publication | Submission | Delivery
    deriving stock (Data, Eq, Generic, Ord, Show)


data Issuance = Issuance {
    issuedOn :: Day
    , channel :: IssueChannel
    , recipient :: Text
    , externalRef :: Maybe Text
    , issueNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportLineage
    = Original
    | -- | 未交付の版の差し替え（RV4）。
      Replaces ReportId Reason
    | -- | 過年度誤謬の修正再表示（FR-RPT-023）。
      Restates ReportId (NonEmpty DecisionId)
    | -- | 会計方針の遡及適用（FR-RPT-024）。
      RetrospectivelyApplies ReportId PolicyRef (NonEmpty DecisionId)
    | -- | 表示方法の変更による組替え（FR-RPT-025）。
      Reclassifies ReportId Reason
    deriving stock (Data, Eq, Generic, Show)


data ReportEdition = ReportEdition {
    reportTitle :: Text
    , reportNotes :: [Text]
    , reportLineage :: ReportLineage
    }
    deriving stock (Data, Eq, Generic, Show)


originalEdition :: ReportKind -> ReportEdition
originalEdition kind = ReportEdition title [] Original
    where
        title = case kind of
            TrialBalance -> "試算表"
            BalanceSheet -> "貸借対照表"
            IncomeStatement -> "損益計算書"


amendedTarget :: ReportLineage -> Maybe ReportId
amendedTarget = \case
    Restates target _ -> Just target
    RetrospectivelyApplies target _ _ -> Just target
    Reclassifies target _ -> Just target
    Original -> Nothing
    Replaces _ _ -> Nothing
