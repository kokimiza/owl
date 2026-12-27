module Domain.EntityLifecycleSpec (spec) where

import Test.Hspec hiding (after)

import Domain.EntityLifecycle
import Domain.Period.FiscalYear (FiscalYearId (..))
import Support.Fixtures


change :: FiscalYearChangeInput
change =
    FiscalYearChangeInput {
        changeFiscalYear = FiscalYearId "FY2027-04"
        , changeDecidedOn = day 2027 1 15
        , changeReason = "親会社の決算期に合わせる"
        }


closure :: ClosureInput
closure =
    ClosureInput {
        closureKind = BusinessClosure
        , closureEffectiveOn = day 2030 12 31
        , closureReason = "制作活動を終了する"
        }


assessment :: GoingConcernAssessmentInput
assessment =
    GoingConcernAssessmentInput {
        assessmentOn = day 2027 12 31
        , assessmentPeriodLabel = "2027年"
        , assessmentConclusion = MaterialUncertainty
        , assessmentBasis = "収益がなく、制作費の支出が続いている"
        , assessmentManagementPlan = Just "受注活動と支出の見直しを四半期ごとに行う"
        , assessmentEvaluator = "本人"
        }


stateFrom :: [LifecycleCommand] -> Either [LifecycleError] LifecycleState
stateFrom = go emptyLifecycle
    where
        go state [] = Right state
        go state (c : cs) =
            decide [FiscalYearId "FY2027-04"] c state
                >>= \events -> go (foldl' applyEvent state events) cs


after :: [LifecycleCommand] -> LifecycleCommand -> Either [LifecycleError] [LifecycleEvent]
after setup command = stateFrom setup >>= decide [FiscalYearId "FY2027-04"] command


spec :: Spec
spec = describe "Domain.EntityLifecycle（6.29）" $ do
    it "LC5 決算期変更は対象の事業年度と理由を記録する" $ do
        let
            result = stateFrom [RecordFiscalYearChange (mkId 1) change]
        fmap (length . fiscalYearChangesOf) result `shouldBe` Right 1

    it "存在しない事業年度への決算期変更は拒否する" $
        decide
            []
            (RecordFiscalYearChange (mkId 1) change)
            emptyLifecycle
            `shouldRejectWith` UnknownChangeFiscalYear (FiscalYearId "FY2027-04")

    it "同じ事業年度への決算期変更の二重記録と理由の欠落は拒否する" $ do
        after
            [RecordFiscalYearChange (mkId 1) change]
            (RecordFiscalYearChange (mkId 2) change)
            `shouldRejectWith` FiscalYearChangeAlreadyRecorded (FiscalYearId "FY2027-04")
        after [] (RecordFiscalYearChange (mkId 1) change {changeReason = " "})
            `shouldRejectWith` BlankLifecycleReason

    it "廃業を記録でき、同じ種類の二重記録は拒否する" $ do
        let
            result = stateFrom [RecordClosure (mkId 1) closure]
        fmap (length . closuresOf) result `shouldBe` Right 1
        after [RecordClosure (mkId 1) closure] (RecordClosure (mkId 2) closure)
            `shouldRejectWith` ClosureAlreadyRecorded BusinessClosure

    it "清算完了は解散の記録なしには記録できない" $
        after
            []
            (RecordClosure (mkId 1) closure {closureKind = LiquidationCompleted})
            `shouldRejectWith` LiquidationWithoutDissolution

    it "解散の後に清算完了を記録でき、日付の逆転は拒否する" $ do
        let
            dissolved = closure {closureKind = Dissolution, closureEffectiveOn = day 2030 6 30}
            liquidated = closure {closureKind = LiquidationCompleted, closureEffectiveOn = day 2030 12 31}
        fmap
            (length . closuresOf)
            (stateFrom [RecordClosure (mkId 1) dissolved, RecordClosure (mkId 2) liquidated])
            `shouldBe` Right 2
        after
            [RecordClosure (mkId 1) dissolved]
            (RecordClosure (mkId 2) liquidated {closureEffectiveOn = day 2030 6 29})
            `shouldRejectWith` ClosureDateOutOfOrder

    it "継続企業の評価は結論・根拠・対応策・評価者を記録する" $ do
        let
            result = stateFrom [RecordGoingConcernAssessment (mkId 1) assessment]
        fmap (length . goingConcernAssessmentsOf) result `shouldBe` Right 1
        fmap (latestGoingConcernConclusion) result `shouldBe` Right (Just MaterialUncertainty)

    it "重要な不確実性がある場合は対応策が必須" $
        after
            []
            (RecordGoingConcernAssessment (mkId 1) assessment {assessmentManagementPlan = Nothing})
            `shouldRejectWith` ManagementPlanRequired (mkId 1)

    it "根拠・評価者・対象期間の欠落は拒否する" $ do
        after [] (RecordGoingConcernAssessment (mkId 1) assessment {assessmentBasis = ""})
            `shouldRejectWith` BlankAssessmentBasis (mkId 1)
        after [] (RecordGoingConcernAssessment (mkId 1) assessment {assessmentEvaluator = " "})
            `shouldRejectWith` BlankAssessmentEvaluator (mkId 1)
        after [] (RecordGoingConcernAssessment (mkId 1) assessment {assessmentPeriodLabel = ""})
            `shouldRejectWith` BlankAssessmentPeriod (mkId 1)

    it "同じIDの二重記録は拒否する" $
        after
            [RecordGoingConcernAssessment (mkId 1) assessment]
            (RecordGoingConcernAssessment (mkId 1) assessment)
            `shouldRejectWith` LifecycleRecordAlreadyExists (mkId 1)

    it "最新の結論は、記録した順ではなく評価した日で決まる" $ do
        let
            newer =
                assessment {
                    assessmentOn = day 2028 12 31
                    , assessmentPeriodLabel = "2028年"
                    , assessmentConclusion = NoMaterialUncertainty
                    }
            record n = RecordGoingConcernAssessment (mkId n)
            latest = fmap latestGoingConcernConclusion . stateFrom
        latest [record 1 newer, record 2 assessment] `shouldBe` Right (Just NoMaterialUncertainty)
        latest [record 1 assessment, record 2 newer] `shouldBe` Right (Just NoMaterialUncertainty)

    it "同じ期間を同じ日に評価し直したら、後の結論が残る" $
        fmap
            latestGoingConcernConclusion
            ( stateFrom
                [ RecordGoingConcernAssessment (mkId 1) assessment
                , RecordGoingConcernAssessment (mkId 2) assessment {assessmentConclusion = NoMaterialUncertainty}
                ]
            )
            `shouldBe` Right (Just NoMaterialUncertainty)
