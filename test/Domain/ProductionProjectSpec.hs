module Domain.ProductionProjectSpec (spec) where

import Test.Hspec hiding (after)

import Domain.ProductionProject
import Support.Fixtures


pid :: Int -> ProductionProjectId
pid = mkId


film :: ProductionProjectInput
film =
    ProductionProjectInput {
        projectTitle = "ハカガハラ旧伝"
        , projectStartedOn = day 2026 1 1
        }


stateFrom :: [ProductionProjectCommand] -> Either [ProductionProjectError] ProductionProjectState
stateFrom = go emptyProductionProjects
    where
        go state [] = Right state
        go state (c : cs) = decide c state >>= \events -> go (foldl' applyEvent state events) cs


after
    :: [ProductionProjectCommand]
    -> ProductionProjectCommand
    -> Either [ProductionProjectError] [ProductionProjectEvent]
after setup command = stateFrom setup >>= decide command


spec :: Spec
spec = describe "Domain.ProductionProject（6.28）" $ do
    it "プロジェクトを登録し、制作費累計が導出できる" $ do
        let
            result =
                stateFrom
                    [ RegisterProductionProject (pid 1) film
                    , RecordProductionCost (pid 1) (day 2026 2 1) (yen 50000) "機材"
                    , RecordProductionCost (pid 1) (day 2026 3 1) (yen 30000) "素材"
                    ]
        fmap (fmap productionCostTotal . findProductionProject (pid 1)) result
            `shouldBe` Right (Just (yen 80000))

    it "PD1 制作中→完成→公開の遷移ができる" $ do
        let
            result =
                stateFrom
                    [ RegisterProductionProject (pid 1) film
                    , CompleteProductionProject (pid 1) (day 2027 1 1)
                    , ReleaseProductionProject (pid 1) (day 2027 6 1)
                    ]
        fmap (fmap projectStateOf . findProductionProject (pid 1)) result
            `shouldBe` Right (Just (Released (day 2027 6 1)))

    it "PD1 完成前の公開は拒否する" $
        after
            [RegisterProductionProject (pid 1) film]
            (ReleaseProductionProject (pid 1) (day 2027 6 1))
            `shouldRejectWith` InvalidProjectTransition (pid 1)

    it "PD1 公開後の完成への逆行は拒否する" $
        after
            [ RegisterProductionProject (pid 1) film
            , CompleteProductionProject (pid 1) (day 2027 1 1)
            , ReleaseProductionProject (pid 1) (day 2027 6 1)
            ]
            (CompleteProductionProject (pid 1) (day 2027 7 1))
            `shouldRejectWith` InvalidProjectTransition (pid 1)

    it "PD3 中止には理由が必須" $
        after
            [RegisterProductionProject (pid 1) film]
            (AbandonProductionProject (pid 1) (day 2027 1 1) " ")
            `shouldRejectWith` AbandonReasonRequired (pid 1)

    it "中止したプロジェクトへの制作費記録は拒否する" $
        after
            [ RegisterProductionProject (pid 1) film
            , AbandonProductionProject (pid 1) (day 2027 1 1) "回収可能性なしと評価"
            ]
            (RecordProductionCost (pid 1) (day 2027 2 1) (yen 1000) "追加")
            `shouldRejectWith` ProjectClosed (pid 1)

    it "題名が空の登録は拒否する" $
        after [] (RegisterProductionProject (pid 1) film {projectTitle = ""})
            `shouldRejectWith` BlankProjectTitle

    it "同じIDの二重登録は拒否する" $
        after [RegisterProductionProject (pid 1) film] (RegisterProductionProject (pid 1) film)
            `shouldRejectWith` ProductionProjectAlreadyRegistered (pid 1)

    it "負の制作費は拒否する" $
        after
            [RegisterProductionProject (pid 1) film]
            (RecordProductionCost (pid 1) (day 2026 2 1) (yen (-1)) "返金")
            `shouldRejectWith` InvalidProductionCost (pid 1)

    it "開始日より前の完成は拒否する" $
        after
            [RegisterProductionProject (pid 1) film]
            (CompleteProductionProject (pid 1) (day 2025 12 31))
            `shouldRejectWith` ProjectDateOutOfOrder (pid 1)

    it "未登録プロジェクトへの操作は拒否する" $
        after [] (CompleteProductionProject (pid 99) (day 2027 1 1))
            `shouldRejectWith` ProductionProjectNotFound (pid 99)

    it "PD6 同じ内容の制作費は両方とも累計に入り、記録した順に依らず日付の順に並ぶ" $ do
        let
            cost d = RecordProductionCost (pid 1) (day 2026 2 d) (yen 1000) "外注費"
            costs =
                fmap (fmap productionCostsOf . findProductionProject (pid 1))
                    . stateFrom
                    . (RegisterProductionProject (pid 1) film :)
        costs [cost 2, cost 1, cost 2] `shouldBe` costs [cost 1, cost 2, cost 2]
        fmap (fmap (map costOn)) (costs [cost 2, cost 1, cost 2])
            `shouldBe` Right (Just [day 2026 2 1, day 2026 2 2, day 2026 2 2])
