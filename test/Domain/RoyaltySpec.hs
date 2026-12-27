module Domain.RoyaltySpec (spec) where

import Test.Hspec hiding (after)

import Domain.Contract (ContractId)
import Domain.Royalty
import Support.Fixtures


estimate :: RoyaltyEstimateInput
estimate =
    RoyaltyEstimateInput {
        estimateContract = mkId 10
        , estimatePeriodStart = day 2027 4 1
        , estimatePeriodEnd = day 2027 6 30
        , estimateMethod = ExpectedValue
        , estimateAmount = yen 100000
        , estimateConstrainedAmount = Just (yen 60000)
        , estimateConstraintReason = Just "返品率の実績がなく、戻入の可能性を排除できない"
        , estimateBasis = "契約の料率と販売見込み"
        , estimateRecordedOn = day 2027 4 15
        }


report :: RoyaltyReportInput
report =
    RoyaltyReportInput {
        reportContract = mkId 10
        , reportPeriodStart = day 2027 4 1
        , reportPeriodEnd = day 2027 6 30
        , reportAmount = yen 75000
        , reportReportedOn = day 2027 7 20
        , reportNote = "ライセンシーの四半期報告"
        }


-- | 帳簿にある契約は一つだけ。
isKnown :: ContractId -> Bool
isKnown = (== mkId 10)


stateFrom :: [RoyaltyCommand] -> Either [RoyaltyError] RoyaltyState
stateFrom = go emptyRoyalties
    where
        go state [] = Right state
        go state (c : cs) = decide isKnown c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [RoyaltyCommand] -> RoyaltyCommand -> Either [RoyaltyError] [RoyaltyEvent]
after setup command = stateFrom setup >>= decide isKnown command


spec :: Spec
spec = describe "Domain.Royalty（6.28）" $ do
    it "PD5 見積りは上書きせず履歴として残り、最新が有効額になる" $ do
        let
            revised =
                estimate {
                    estimateAmount = yen 120000
                    , estimateConstrainedAmount = Just (yen 80000)
                    , estimateRecordedOn = day 2027 5 15
                    }
            result =
                stateFrom
                    [ RecordRoyaltyEstimate (mkId 1) estimate
                    , RecordRoyaltyEstimate (mkId 2) revised
                    ]
        fmap (length . estimatesForContract (mkId 10)) result `shouldBe` Right 2
        fmap
            (fmap effectiveEstimateAmount . latestEstimateFor (mkId 10) (day 2027 4 1) (day 2027 6 30))
            result
            `shouldBe` Right (Just (yen 80000))

    it "制約がない場合は見積額が有効額になる" $ do
        let
            plain = estimate {estimateConstrainedAmount = Nothing, estimateConstraintReason = Nothing}
        effectiveEstimateAmount (RoyaltyEstimate (mkId 1) plain) `shouldBe` yen 100000

    it "報告額と制約後の見積額との差異を照合できる" $ do
        let
            result =
                stateFrom
                    [ RecordRoyaltyEstimate (mkId 1) estimate
                    , RecordRoyaltyReport (mkId 2) report
                    ]
        fmap (reportVariance (RoyaltyReport (mkId 2) report)) result
            `shouldBe` Right (Just (yen 15000))

    it "見積りがない報告の差異は分からないものとして返す" $
        reportVariance (RoyaltyReport (mkId 2) report) emptyRoyalties `shouldBe` Nothing

    it "制約後の金額が見積額を超える場合は拒否する" $
        decide
            isKnown
            (RecordRoyaltyEstimate (mkId 1) estimate {estimateConstrainedAmount = Just (yen 100001)})
            emptyRoyalties
            `shouldRejectWith` ConstrainedAmountExceedsEstimate (mkId 1)

    it "制約には根拠が必須" $
        decide
            isKnown
            (RecordRoyaltyEstimate (mkId 1) estimate {estimateConstraintReason = Just " "})
            emptyRoyalties
            `shouldRejectWith` ConstraintReasonRequired (mkId 1)

    it "負の見積額・報告額は拒否する" $ do
        decide
            isKnown
            ( RecordRoyaltyEstimate
                (mkId 1)
                estimate {
                    estimateAmount = yen (-1)
                    , estimateConstrainedAmount = Nothing
                    , estimateConstraintReason = Nothing
                    }
            )
            emptyRoyalties
            `shouldRejectWith` InvalidRoyaltyAmount (mkId 1)
        decide
            isKnown
            (RecordRoyaltyReport (mkId 2) report {reportAmount = yen (-1)})
            emptyRoyalties
            `shouldRejectWith` InvalidReportAmount (mkId 2)

    it "期間の逆転と根拠の欠落は拒否する" $ do
        decide
            isKnown
            (RecordRoyaltyEstimate (mkId 1) estimate {estimatePeriodEnd = day 2027 3 31})
            emptyRoyalties
            `shouldRejectWith` RoyaltyPeriodOutOfOrder (mkId 1)
        decide
            isKnown
            (RecordRoyaltyEstimate (mkId 1) estimate {estimateBasis = ""})
            emptyRoyalties
            `shouldRejectWith` BlankEstimateBasis (mkId 1)

    it "帳簿にない契約への見積りと報告は拒否する" $ do
        after [] (RecordRoyaltyEstimate (mkId 1) estimate {estimateContract = mkId 11})
            `shouldRejectWith` RoyaltyContractNotFound (mkId 11)
        after [] (RecordRoyaltyReport (mkId 2) report {reportContract = mkId 11})
            `shouldRejectWith` RoyaltyContractNotFound (mkId 11)

    it "同じIDの二重記録は拒否する" $
        after
            [RecordRoyaltyEstimate (mkId 1) estimate]
            (RecordRoyaltyEstimate (mkId 1) estimate)
            `shouldRejectWith` RoyaltyRecordAlreadyExists (mkId 1)
