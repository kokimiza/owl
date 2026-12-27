-- | 届いた決算期の変更・廃業・継続企業の評価の記録（eyrie の設計書 8.4）。
module Domain.Book.Step.LifecycleSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.EntityLifecycle
import Domain.Event
import Domain.Period.FiscalYear (FiscalYearId (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping


spec :: Spec
spec = describe "step for the entity lifecycle" $ do
    created <- runIO bookCreated
    let
        empty' = nothingJudged {judgedBook = created}
        beside setup x y = do
            b <- if null setup then Right empty' else put empty' (1, [], decided empty' setup)
            outcomeIn [1] b (decided b x) (decided b y)
        close n kind date because = WriteLifecycle (RecordClosure (mkId n) (ClosureInput kind date because))
        dissolved = close 1 Dissolution (day 2030 6 30) "解散"
        liquidated n date = close n LiquidationCompleted date "清算の結了"
        change n because =
            WriteLifecycle
                ( RecordFiscalYearChange
                    (mkId n)
                    (FiscalYearChangeInput (FiscalYearId "FY2027") (day 2027 3 1) because)
                )
        assess = assessOn 31
        assessOn d n label conclusion =
            WriteLifecycle
                ( RecordGoingConcernAssessment
                    (mkId n)
                    (GoingConcernAssessmentInput (day 2027 12 d) label conclusion "収支の見込み" (Just "支出の見直し") "本人")
                )
        entry =
            posted (mkId 70) (entryOf (day 2027 2 1) (accountOf created "1011") (accountOf created "4102") 100)

    it "廃業と記帳は統合する" $
        beside [] [close 1 BusinessClosure (day 2027 1 31) "廃業"] entry `shouldBe` Right Together

    it "同じ廃業は一つにまとめ、日付や理由が違えば人が選ぶ" $ do
        let
            closing n = close n BusinessClosure
        beside [] [closing 1 (day 2030 1 1) "廃業"] [closing 1 (day 2030 1 1) "廃業"] `shouldBe` Right Together
        beside [] [closing 1 (day 2030 1 1) "廃業"] [closing 2 (day 2030 1 2) "廃業"] `shouldBe` Right Chosen
        beside [] [closing 1 (day 2030 1 1) "廃業"] [closing 2 (day 2030 1 1) "転職"] `shouldBe` Right Chosen

    it "種類の違う廃業の記録は、理由が同じでも統合する" $
        beside [] [close 1 BusinessClosure (day 2030 1 1) "引退"] [close 2 Dissolution (day 2030 2 1) "引退"]
            `shouldBe` Right Together

    it "解散の後の清算結了を受け入れ、違う日の結了は人が選ぶ" $
        beside [dissolved] [liquidated 2 (day 2030 12 31)] [liquidated 3 (day 2031 1 31)]
            `shouldBe` Right Chosen

    it "同じ年度の決算期の変更は、同じなら一つにまとめ、違えば人が選ぶ" $ do
        beside [] [change 1 "業務の都合"] [change 1 "業務の都合"] `shouldBe` Right Together
        beside [] [change 1 "業務の都合"] [change 2 "税務の都合"] `shouldBe` Right Chosen

    it "対象期間の違う評価は統合し、同じ期間の違う評価は人が選ぶ" $ do
        beside [] [assess 1 "2027年" MaterialUncertainty] [assess 2 "2028年" MaterialUncertainty]
            `shouldBe` Right Together
        beside [] [assess 1 "2027年" MaterialUncertainty] [assessOn 30 2 "2028年" NoMaterialUncertainty]
            `shouldBe` Right Together
        beside [] [assess 1 "2027年" MaterialUncertainty] [assess 1 "2027年" MaterialUncertainty]
            `shouldBe` Right Together
        beside [] [assess 1 "2027年" MaterialUncertainty] [assess 2 "2027年" NoMaterialUncertainty]
            `shouldBe` Right Chosen

    it "対象期間が違っても、同じ日の評価の結論が違えば人が選ぶ" $
        beside [] [assess 1 "2027年" MaterialUncertainty] [assess 2 "2028年" NoMaterialUncertainty]
            `shouldBe` Right Chosen

    it "同じ日の違う結論でも、知った上での評価なら受け入れる" $
        put
            empty'
            ( 1
            , []
            , decided empty' [assess 1 "2027年" MaterialUncertainty, assess 2 "2028年" NoMaterialUncertainty]
            )
            `shouldSatisfy` taken

    it "知った上での評価のやり直しを受け入れる" $ do
        let
            judged =
                put
                    empty'
                    ( 1
                    , []
                    , decided empty' [assess 1 "2027年" MaterialUncertainty, assess 2 "2027年" NoMaterialUncertainty]
                    )
        fmap (latestGoingConcernConclusion . bookLifecycle . judgedBook) judged
            `shouldBe` Right (Just NoMaterialUncertainty)

    it "判断を通らない記録は断る" $
        for_
            [ ClosureRecorded (mkId 1) (ClosureInput LiquidationCompleted (day 2030 1 1) "解散の記録がない")
            , ClosureRecorded (mkId 1) (ClosureInput BusinessClosure (day 2030 1 1) " ")
            , FiscalYearChangeRecorded
                (mkId 1)
                (FiscalYearChangeInput (FiscalYearId "FY2099") (day 2027 3 1) "登録のない年度")
            , GoingConcernAssessmentRecorded
                (mkId 1)
                (GoingConcernAssessmentInput (day 2027 12 31) "2027年" MaterialUncertainty "根拠" Nothing "本人")
            ]
            \event -> put empty' (1, [], [LifecycleEvent event]) `shouldSatisfy` notAllowed
