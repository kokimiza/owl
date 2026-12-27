-- | 確定した報告の内容のダイジェスト（設計書 6.12）。
module Domain.Reporting.Digest
    ( ReportSeal (..)
    , sealReport
    , digestFigures
    , sealAmended
    , matchesSeal
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Reporting.Breakdown
import Domain.Reporting.Edition
import Domain.Reporting.Error (ReportLine (..))
import Domain.Reporting.Figure
import Domain.Shared.Digest
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (reasonToText)


{- | 確定した報告の内容の要約。数値（表題・注記・系譜を含む）は、保存した報告書だけで確かめられる。寄与明細は、
計算し直したものと比べる。
-}
data ReportSeal = ReportSeal {
    sealedFigures :: !(Digest 'ReportFiguresPurpose)
    , sealedContributions :: !(Digest 'ReportContributionsPurpose)
    }
    deriving stock (Data, Eq, Generic, Show)


sealReport :: ReportEdition -> [Figure] -> Breakdown -> ReportSeal
sealReport edition figures = ReportSeal (digestFigures edition figures) . digestContributions


-- | 修正した版の要約。寄与明細は元の版と同じなので、その要約を引き継ぐ。
sealAmended :: ReportSeal -> ReportEdition -> [Figure] -> ReportSeal
sealAmended original edition figures = original {sealedFigures = digestFigures edition figures}


-- | 数値と寄与明細が、確定したときのものと同じか。
matchesSeal :: ReportEdition -> [Figure] -> Breakdown -> ReportSeal -> Bool
matchesSeal edition figures contributed = (== sealReport edition figures contributed)


-- | 行の識別の順に並べる。表示の木によらないので、組替えた版でも同じになる。
digestContributions :: Breakdown -> Digest 'ReportContributionsPurpose
digestContributions = sha256Text . encodeList part . breakdownLines
    where
        part (line, contributions) = lineText line <> encodeList encodeContribution contributions
        lineText = \case
            AccountLine (Id account) -> frameFields ["account", UUID.toText account]
            DerivedLine key -> frameFields ["derived", key]


-- | 表題・注記・系譜と表示行。
digestFigures :: ReportEdition -> [Figure] -> Digest 'ReportFiguresPurpose
digestFigures edition figures =
    sha256Text . frameFields $
        [reportTitle edition, frameFields (reportNotes edition), lineage, encodeList encodeFigure figures]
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
                <> encodeList encodeFigure (figureChildren figure)
                <> if null (figureEffects figure) then mempty else encodeList encodeEffect (figureEffects figure)
        encodeEffect (Id decision, amount) = frameFields [UUID.toText decision, encodeMoney amount]


encodeContribution :: (LineId, Money) -> T.Text
encodeContribution (LineId (Id entry) number, amount) =
    frameFields [UUID.toText entry, T.show number, encodeMoney amount]


encodeMoney :: Money -> T.Text
encodeMoney (Money currency amount) = T.show currency <> ":" <> T.show amount


encodeList :: (a -> T.Text) -> [a] -> T.Text
encodeList encode values = frameFields (T.show (length values) : map encode values)
