module Domain.TaxReturnSpec (spec) where

import Data.Either (isRight)
import Data.Text (pack)
import Test.Hspec hiding (after)

import Domain.TaxReturn
import Domain.Taxpayer.Profile (TaxPeriodId, mkTaxPeriodId)
import Support.Fixtures


rid :: Int -> TaxReturnId
rid = mkId


periodOf :: String -> TaxPeriodId
periodOf name = case mkTaxPeriodId (pack name) of
    Just period -> period
    Nothing -> periodOf "TP2026"


period2026 :: TaxReturnInput
period2026 =
    TaxReturnInput {
        returnKind = InitialReturn
        , returnTax = IncomeTax
        , returnPeriod = periodOf "TP2026"
        , returnFiledOn = day 2027 3 10
        , returnReport = Nothing
        , returnAmends = Nothing
        , returnReason = Nothing
        , returnDifferences =
            [ FilingDifference "事業所得" (yen 1000000) (yen 980000) (Just "必要経費の計上漏れを申告で調整")
            ]
        }


-- | 2026 年と 2027 年の課税期間が記録され、番号 1 の報告だけが確定している。
known :: TaxReturnContext
known = TaxReturnContext (`elem` map periodOf ["TP2026", "TP2027"]) (== mkId 1)


stateFrom :: [TaxReturnCommand] -> Either [TaxReturnError] TaxReturnState
stateFrom = go emptyTaxReturns
    where
        go state [] = Right state
        go state (c : cs) = decide known c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [TaxReturnCommand] -> TaxReturnCommand -> Either [TaxReturnError] [TaxReturnEvent]
after setup command = stateFrom setup >>= decide known command


spec :: Spec
spec = describe "Domain.TaxReturn（6.30）" $ do
    it "申告を記録し、帳簿との差異が導出できる" $ do
        let
            result = stateFrom [RecordTaxReturn (rid 1) period2026]
        fmap (fmap totalDifference . findTaxReturn (rid 1)) result
            `shouldBe` Right (Just (yen (-20000)))

    it "WH3 訂正申告は元の申告を参照し、元の記録は変わらない" $ do
        let
            amended =
                period2026 {
                    returnKind = AmendedReturn
                    , returnFiledOn = day 2027 5 1
                    , returnAmends = Just (rid 1)
                    , returnReason = Just "経費の計上漏れ"
                    , returnDifferences = []
                    }
            result = stateFrom [RecordTaxReturn (rid 1) period2026, RecordTaxReturn (rid 2) amended]
        fmap (fmap (length . returnDifferencesOf) . findTaxReturn (rid 1)) result
            `shouldBe` Right (Just 1)
        fmap (fmap returnAmendsOf . findTaxReturn (rid 2)) result
            `shouldBe` Right (Just (Just (rid 1)))

    it "WH3 訂正申告が元の申告を参照しない場合は拒否する" $
        after
            [RecordTaxReturn (rid 1) period2026]
            ( RecordTaxReturn
                (rid 2)
                period2026 {returnKind = AmendedReturn, returnReason = Just "訂正"}
            )
            `shouldRejectWith` AmendmentWithoutOriginal (rid 2)

    it "WH3 訂正申告の対象期間が元の申告と違う場合は拒否する" $
        after
            [RecordTaxReturn (rid 1) period2026]
            ( RecordTaxReturn
                (rid 2)
                period2026 {
                    returnKind = AmendedReturn
                    , returnPeriod = periodOf "TP2027"
                    , returnAmends = Just (rid 1)
                    , returnReason = Just "訂正"
                    }
            )
            `shouldRejectWith` AmendmentPeriodMismatch (rid 2)

    it "更正は元の申告と理由が必須（型のみ）" $
        after
            [RecordTaxReturn (rid 1) period2026]
            ( RecordTaxReturn
                (rid 2)
                period2026 {returnKind = CorrectionByAuthority, returnAmends = Just (rid 1)}
            )
            `shouldRejectWith` AmendmentReasonRequired (rid 2)

    it "当初の申告が他の申告を参照する場合は拒否する" $
        after
            [RecordTaxReturn (rid 1) period2026]
            (RecordTaxReturn (rid 2) period2026 {returnAmends = Just (rid 1)})
            `shouldRejectWith` InitialReturnAmends (rid 2)

    it "存在しない申告への訂正は拒否する" $
        after
            []
            ( RecordTaxReturn
                (rid 2)
                period2026 {
                    returnKind = AmendedReturn
                    , returnAmends = Just (rid 99)
                    , returnReason = Just "訂正"
                    }
            )
            `shouldRejectWith` OriginalReturnNotFound (rid 99)

    it "同じIDの二重記録は拒否する" $
        after [RecordTaxReturn (rid 1) period2026] (RecordTaxReturn (rid 1) period2026)
            `shouldRejectWith` TaxReturnAlreadyRecorded (rid 1)

    it "FR-AMD-004 基礎にした報告は、確定した報告だけを受け入れる" $ do
        after [] (RecordTaxReturn (rid 1) period2026 {returnReport = Just (mkId 1)}) `shouldSatisfy` isRight
        after [] (RecordTaxReturn (rid 1) period2026 {returnReport = Just (mkId 2)})
            `shouldRejectWith` ReturnReportNotFound (mkId 2)

    it "FR-AMD-004 記録していない課税期間の申告は拒否する" $
        after [] (RecordTaxReturn (rid 1) period2026 {returnPeriod = periodOf "TP2030"})
            `shouldRejectWith` ReturnPeriodNotRecorded (periodOf "TP2030")

    it "差異の項目名が空の記録は拒否する" $
        after
            []
            ( RecordTaxReturn
                (rid 1)
                period2026 {returnDifferences = [FilingDifference "" (yen 1) (yen 1) Nothing]}
            )
            `shouldRejectWith` BlankDifferenceLabel
