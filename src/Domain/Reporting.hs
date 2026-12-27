{-# LANGUAGE MultiWayIf #-}

-- | 確定報告と報告版のライフサイクル（設計書 6.12・6.17.7〜6.17.8）。報告の計算と修正版の数値は下位のモジュールにある。
module Domain.Reporting
    ( ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportBasis (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , Figure
    , figureKey
    , figureAmount
    , figureChildren
    , Breakdown
    , breakdown
    , breakdownOf
    , breakdownLines
    , directContributions
    , allContributions
    , figureWithDescendants
    , figureDebit
    , figureCredit
    , figureLabel
    , figureAccount
    , figureEffects
    , DerivedLine (..)
    , derivedLineOf
    , ReportLine (..)
    , Statement
    , statementStatus
    , statementFigures
    , statementSpec
    , statementPolicies
    , statementLimitations
    , statementCurrency
    , rangeIncludes
    , standingRange
    , ReportContext (..)
    , currentSpecificationVersion
    , report
    , ReportEdition (..)
    , ReportLineage (..)
    , AmendContext (..)
    , amendReport
    , originalEdition
    , amendedTarget
    , finalizedEdition
    , finalizeEdition
    , hasSameAmounts
    , FinalizedReport
    , finalizedId
    , finalizedKind
    , finalizedStatement
    , finalizedSpec
    , finalizedSeal
    , ReportSeal (..)
    , IssueChannel (..)
    , Issuance (..)
    , approvedOn
    , issuances
    , approveReport
    , issueReport
    , ReportState
    , emptyReports
    , findReport
    , allReports
    , Finalization (..)
    , ReportEvent (..)
    , ReportError (..)
    , Reproduction (..)
    , verifyReport
    , comparableReports
    , driftedReports
    , reproduceBreakdown
    , finalize
    , applyEvent
    )
where

import Domain.Reporting.AmendService
import Domain.Reporting.Amendment
import Domain.Reporting.Breakdown
import Domain.Reporting.Digest
import Domain.Reporting.DriftService
import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.Figure
import Domain.Reporting.FinalizeService
import Domain.Reporting.IssueService
import Domain.Reporting.State
import Domain.Reporting.Statement

