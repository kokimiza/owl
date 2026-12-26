{-# LANGUAGE MultiWayIf #-}

-- | 確定した報告の内容のダイジェスト（設計書 6.12）。
module Domain.Reporting.Digest
    ( digestReport
    )
where

import Data.Foldable (toList)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Reporting.Contributions (contributionList)
import Domain.Reporting.Edition
import Domain.Reporting.Statement
import Domain.Shared.Digest (ReportDigest, frameFields, sha256Text)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (reasonToText)


digestReport :: ReportEdition -> [Figure] -> ReportDigest
digestReport edition figures =
    sha256Text
        ( frameFields
            [reportTitle edition, frameFields (reportNotes edition), lineage, encodeList encodeFigure figures]
        )
    where
        lineage = case reportLineage edition of
            Original -> "original"
            Replaces (Id target) why -> frameFields ["replaces", UUID.toText target, reasonToText why]
            Restates (Id target) decisions -> frameFields ["restates", UUID.toText target, encodeDecisions decisions]
            RetrospectivelyApplies (Id target) policy decisions ->
                frameFields
                    ["retrospectively-applies", UUID.toText target, displayPolicyRef policy, encodeDecisions decisions]
            Reclassifies (Id target) why -> frameFields ["reclassifies", UUID.toText target, reasonToText why]
        encodeDecisions = encodeList encodeId . toList
        encodeId (Id x) = UUID.toText x
        encodeFigure figure =
            frameFields
                [ figureKey figure
                , figureLabel figure
                , encodeMoney (figureAmount figure)
                , encodeMoney (figureDebit figure)
                , encodeMoney (figureCredit figure)
                ]
                <> encodeList encodeContribution (contributionList (figureContributions figure))
                <> encodeList encodeFigure (figureChildren figure)
                <> if null (figureEffects figure) then mempty else encodeList encodeEffect (figureEffects figure)
        encodeEffect (Id decision, amount) = frameFields [UUID.toText decision, encodeMoney amount]
        encodeContribution (LineId (Id entry) number, amount) =
            frameFields [UUID.toText entry, T.show number, encodeMoney amount]
        encodeMoney (Money currency amount) = T.show currency <> ":" <> T.show amount
        encodeList encode values = frameFields (T.show (length values) : map encode values)
