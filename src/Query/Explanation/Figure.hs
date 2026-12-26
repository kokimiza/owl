-- | 財務諸表の表示行はどう集計されたか（FR-TRC-020〜023）
module Query.Explanation.Figure
    ( FigureExplanation (..)
    , explainFigure
    )
where

import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)

import Domain.Book (bookReports)
import Domain.Shared.Id (LineId (..), PolicyRef)
import Domain.Shared.Money (Money (..), functionalMoney, minor)
import Domain.Shared.Ref (EntityRef (..))
import Query.ReportBreakdowns (findBreakdown)
import Query.Traceability

import Domain.Decision qualified as Decision
import Domain.Reporting qualified as Report


-- 表示行 ---------------------------------------------------------------------

data FigureExplanation = FigureExplanation {
    figureExplanationRef :: FigureRef
    , figureExplanationLabel :: Text
    , figureExplanationAmount :: Money
    , figureExplanationDebit :: Money
    , figureExplanationCredit :: Money
    , figureExplanationSpec :: Report.ReportSpec
    , figureExplanationPolicies :: [PolicyRef]
    , figureExplanationContributions :: [(LineId, Money)]
    , figureExplanationContributionsTotal :: Money
    , figureExplanationEffects :: [(Decision.DecisionId, Money)]
    , figureExplanationEffectsTotal :: Money
    , figureExplanationUnexplained :: Money
    , figureExplanationChildren :: [Text]
    , figureExplanationGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 財務諸表の表示行はどう集計されたか（FR-TRC-020〜023）。
寄与額と期間別影響額で説明できない部分は 'UnexplainedAmount' として明示する。
-}
explainFigure :: TraceProjection -> FigureRef -> Either TraceError FigureExplanation
explainFigure projection ref =
    case find (\r -> Report.finalizedId r == figureRefReport ref) (Report.allReports (bookReports state)) of
        Nothing -> Left (UnknownNode (EntityNode (RefReport (figureRefReport ref))))
        Just report ->
            case find
                (\f -> Report.figureKey f == figureRefKey ref)
                (concatMap Report.figureWithDescendants (Report.statementFigures (Report.finalizedStatement report))) of
                Nothing -> Left (UnknownNode (FigureNode ref))
                Just figure ->
                    let
                        -- 小計・合計の行は、子の行の明細も含めて説明する
                        reproduced = findBreakdown (projectionBreakdowns projection) (figureRefReport ref)
                        contributions = foldMap (`Report.allContributions` figure) reproduced
                        contributionsTotal =
                            sum [minor amount | (_, amount) <- contributions]
                        effectsTotal =
                            sum [minor amount | (_, amount) <- Report.figureEffects figure]
                        unexplained =
                            minor (Report.figureAmount figure) - contributionsTotal - effectsTotal
                    in
                        Right
                            FigureExplanation {
                                figureExplanationRef = ref
                                , figureExplanationLabel = Report.figureLabel figure
                                , figureExplanationAmount = Report.figureAmount figure
                                , figureExplanationDebit = Report.figureDebit figure
                                , figureExplanationCredit = Report.figureCredit figure
                                , figureExplanationSpec =
                                    Report.statementSpec (Report.finalizedStatement report)
                                , figureExplanationPolicies =
                                    Report.statementPolicies (Report.finalizedStatement report)
                                , figureExplanationContributions = contributions
                                , figureExplanationContributionsTotal = functionalMoney contributionsTotal
                                , figureExplanationEffects = Report.figureEffects figure
                                , figureExplanationEffectsTotal = functionalMoney effectsTotal
                                , figureExplanationUnexplained = functionalMoney unexplained
                                , figureExplanationChildren =
                                    map Report.figureKey (Report.figureChildren figure)
                                , figureExplanationGaps =
                                    [ContributionsNotReproduced | isNothing reproduced]
                                        <> [UnexplainedAmount (functionalMoney unexplained) | unexplained /= 0]
                                }
    where
        state = projectionState projection
