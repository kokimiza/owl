-- | 届いた制作プロジェクトとロイヤリティの記録（eyrie の設計書 8.4）。
module Domain.Book.Step.ProductionSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import Test.Hspec hiding (after)

import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.ProductionProject
import Domain.Royalty
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Contract qualified as Contract


spec :: Spec
spec = describe "step for production and royalties" $ do
    created <- runIO bookCreated
    let
        film = mkId 1
        license = mkId 900
        empty' = nothingJudged {judgedBook = created}
        project = WriteProductionProject
        cost amount = project (RecordProductionCost film (day 2027 2 1) (yen amount) "外注費")
        complete d = project (CompleteProductionProject film (day 2027 6 d))
        release d = project (ReleaseProductionProject film (day 2027 7 d))
        abandon because = project (AbandonProductionProject film (day 2027 6 1) because)
        estimate n amount =
            WriteRoyalty
                ( RecordRoyaltyEstimate
                    (mkId n)
                    ( RoyaltyEstimateInput
                        license
                        (day 2027 4 1)
                        (day 2027 6 30)
                        ExpectedValue
                        (yen amount)
                        Nothing
                        Nothing
                        "料率と販売見込み"
                        (day 2027 4 15)
                    )
                )
        report n amount =
            WriteRoyalty
                ( RecordRoyaltyReport
                    (mkId n)
                    (RoyaltyReportInput license (day 2027 4 1) (day 2027 6 30) (yen amount) (day 2027 7 20) "四半期報告")
                )
        events =
            decided
                empty'
                [ project (RegisterProductionProject film (ProductionProjectInput "制作物" (day 2027 1 1)))
                , project (RegisterProductionProject (mkId 2) (ProductionProjectInput "別の制作物" (day 2027 1 1)))
                , WriteContract (Contract.RegisterContract license licenseInput)
                ]
        licenseInput =
            Contract.ContractInput {
                Contract.contractTitle = "使用許諾"
                , Contract.contractKind = Contract.LeaseContract
                , Contract.contractCounterparty = Nothing
                , Contract.contractStartsOn = day 2027 1 1
                , Contract.contractEndsOn = Nothing
                , Contract.contractRenewal = Contract.NoRenewal
                , Contract.contractNoticeDays = 0
                , Contract.contractPayment = Nothing
                , Contract.contractNote = Nothing
                }
        base = put empty' (1, [], events)
        after setup = (\b -> let written = decided b setup in put b (2, [1], written)) =<< base
        beside setup x y = after setup >>= \b -> outcomeIn [1, 2] b (decided b x) (decided b y)
        costsIn judged =
            maybe [] productionCostsOf (findProductionProject film (bookProductionProjects (judgedBook judged)))

    describe "制作プロジェクト" $ do
        it "登録・制作費・完成・公開を一台で記録したものを受け入れる" $
            fmap (length . costsIn) (after [cost 100, complete 1, release 1]) `shouldBe` Right 1

        it "PD6 並行した制作費は、違う内容でも同じ内容でも、どちらも残す" $ do
            beside [] [cost 100] [cost 200] `shouldBe` Right Together
            beside [] [cost 100] [cost 100] `shouldBe` Right Together
            let
                both = do
                    b <- after []
                    let
                        written = decided b [cost 100]
                    put b (101, [1, 2], written) >>= \s -> put s (102, [1, 2], written)
            fmap (length . costsIn) both `shouldBe` Right 2

        it "制作費と完成は統合する" $
            beside [] [cost 100] [complete 1] `shouldBe` Right Together

        it "別々のプロジェクトの記録は統合する" $
            beside [] [complete 1] [project (AbandonProductionProject (mkId 2) (day 2027 6 1) "中止")]
                `shouldBe` Right Together

        it "制作費と公開・中止は、人が選ぶ" $ do
            beside [complete 1] [cost 100] [release 1] `shouldBe` Right Chosen
            beside [] [cost 100] [abandon "資金の不足"] `shouldBe` Right Chosen

        it "同じ完成・公開・中止は一つにまとめ、日付や理由が違えば人が選ぶ" $ do
            beside [] [complete 1] [complete 1] `shouldBe` Right Together
            beside [] [complete 1] [complete 2] `shouldBe` Right Chosen
            beside [complete 1] [release 1] [release 1] `shouldBe` Right Together
            beside [complete 1] [release 1] [release 2] `shouldBe` Right Chosen
            beside [] [abandon "資金の不足"] [abandon "資金の不足"] `shouldBe` Right Together
            beside [] [abandon "資金の不足"] [abandon "契約の解除"] `shouldBe` Right Chosen

        it "完成と中止は、人が選ぶ" $
            beside [] [complete 1] [abandon "資金の不足"] `shouldBe` Right Chosen

        it "制作費と完成が三つ以上並行しても、届いた順に依らない" $ do
            let
                results = do
                    b <- after []
                    let
                        completed = decided b [complete 1]
                        released = drop (length completed) (decided b [complete 1, release 1])
                    pure
                        ( ordersOf
                            b
                            ( arrivals
                                [ (3, [1, 2], decided b [cost 200])
                                , (4, [1, 2], decided b [cost 100])
                                , (5, [1, 2], decided b [cost 100])
                                , (6, [1, 2], completed)
                                , (7, [1, 2, 3, 4, 5, 6], released)
                                ]
                            )
                        )
            case results of
                Left refusal -> expectationFailure (show refusal)
                Right judged -> do
                    length judged `shouldBe` 24
                    judged `shouldSatisfy` all taken
                    judged `shouldSatisfy` (\results' -> and (zipWith (==) results' (drop 1 results')))

        it "判断を通らない記録は断る" $
            for_
                [ ProductionCostRecorded film (ProductionCost (day 2026 12 31) (yen 100) "開始日より前")
                , ProductionCostRecorded film (ProductionCost (day 2027 2 1) (yen 0) "0 円")
                , ProductionCostRecorded (mkId 3) (ProductionCost (day 2027 2 1) (yen 100) "登録のない制作物")
                , ProductionProjectReleased film (day 2027 7 1)
                , ProductionProjectAbandoned film (day 2027 6 1) " "
                ]
                \event -> (base >>= \b -> put b (2, [1], [ProductionProjectEvent event])) `shouldSatisfy` notAllowed

    describe "ロイヤリティ" $ do
        it "知った上での見積りの変更は、後のものが最新になる" $ do
            let
                latest judged =
                    fmap
                        (royaltyEstimateIdOf)
                        (latestEstimateFor license (day 2027 4 1) (day 2027 6 30) (bookRoyalties (judgedBook judged)))
            fmap latest (after [estimate 10 100, estimate 11 200]) `shouldBe` Right (Just (mkId 11))

        it "見積りと報告は統合する" $
            beside [] [estimate 10 100] [report 20 90] `shouldBe` Right Together

        it "同じ識別子の同じ見積りは一つにまとめ、控えのある報告は同じ文でも人が選ぶ" $ do
            beside [] [estimate 10 100] [estimate 10 100] `shouldBe` Right Together
            beside [] [report 20 90] [report 20 90] `shouldBe` Right Chosen

        it "同じ契約・同じ期間の違う見積り、違う報告は、人が選ぶ" $ do
            beside [] [estimate 10 100] [estimate 11 200] `shouldBe` Right Chosen
            beside [] [report 20 90] [report 21 80] `shouldBe` Right Chosen

        it "登録のない契約への見積りは断る" $ do
            let
                forged = case listToMaybe (either (const []) (`decided` [estimate 10 100]) base) of
                    Just (RoyaltyEvent (RoyaltyEstimateRecorded i input)) ->
                        [RoyaltyEvent (RoyaltyEstimateRecorded i input {estimateContract = mkId 901})]
                    _ -> []
            (base >>= \b -> put b (2, [1], forged)) `shouldSatisfy` notAllowed
