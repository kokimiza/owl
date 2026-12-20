module Domain.TaxReturnSpec (spec) where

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
        , returnKindLabel = "所得税の確定申告"
        , returnPeriod = periodOf "TP2026"
        , returnFiledOn = day 2027 3 10
        , returnAmends = Nothing
        , returnReason = Nothing
        , returnDifferences =
            [ FilingDifference "事業所得" (yen 1000000) (yen 980000) (Just "必要経費の計上漏れを申告で調整")
            ]
        }


stateFrom :: [TaxReturnCommand] -> Either [TaxReturnError] TaxReturnState
stateFrom = go emptyTaxReturns
    where
        go state [] = Right state
        go state (c : cs) = decide c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [TaxReturnCommand] -> TaxReturnCommand -> Either [TaxReturnError] [TaxReturnEvent]
after setup command = stateFrom setup >>= decide command


spec :: Spec
spec = describe "Domain.TaxReturn（T19-06、6.30）" $ do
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

    it "申告の種類が空の記録は拒否する" $
        after [] (RecordTaxReturn (rid 1) period2026 {returnKindLabel = " "})
            `shouldRejectWith` BlankReturnKindLabel

    it "差異の項目名が空の記録は拒否する" $
        after
            []
            ( RecordTaxReturn
                (rid 1)
                period2026 {returnDifferences = [FilingDifference "" (yen 1) (yen 1) Nothing]}
            )
            `shouldRejectWith` BlankDifferenceLabel
