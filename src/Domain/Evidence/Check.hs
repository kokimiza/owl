{-# LANGUAGE OrPatterns #-}

-- | 証憑の検査（原本のファイルの照合の結果と、必要な証憑の有無）。
module Domain.Evidence.Check
    ( FileStatus (..)
    , checkEvidence
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Evidence.Record
import Domain.Evidence.State
import Domain.Shared.Check (CheckResult)
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Ref

import Domain.Shared.Check qualified as Check


data FileStatus = Intact | Missing | Altered ContentHash | Redacted | NotHashed
    deriving stock (Data, Eq, Generic, Show)


checkEvidence :: Map EvidenceId FileStatus -> [EntityRef] -> EvidenceState -> [CheckResult]
checkEvidence files required state =
    [ checkFiles "CHK-EVD-01" Check.Error (\case Altered _ -> True; _ -> False)
    , checkFiles "CHK-EVD-02" Check.Warning (== Missing)
    , if null required
        then Check.notApplicable "CHK-EVD-03"
        else
            Check.mkCheckResult
                "CHK-EVD-03"
                Check.Warning
                [ Check.Finding [subject]
                | subject <- nubOrd required
                , statusOf subject == NoEvidence
                ]
    , case fileFindings (\status -> status == NotHashed || status == Redacted) of
        [] -> Check.notApplicable "CHK-EVD-04"
        findings -> Check.mkCheckResult "CHK-EVD-04" Check.NotChecked findings
    ]
    where
        statusOf = evidenceStatusOf state
        fileFindings predicate =
            [ Check.Finding [RefEvidence i]
            | i <- Map.keys (evidences state)
            , predicate (Map.findWithDefault NotHashed i files)
            ]
        checkFiles i severity predicate
            | Map.null (evidences state) = Check.notApplicable i
            | otherwise = Check.mkCheckResult i severity (fileFindings predicate)
