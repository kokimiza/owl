-- | 耐用年数・残存価額の見積りの変更（FR-AST-006）。
module Application.Command.Asset.ReviseEstimateSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Asset.ReviseEstimate
import Application.Command.Asset.RunDepreciation
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Asset.ReviseEstimate
import Application.Port.Asset.RunDepreciation
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (EstimateRequest (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Money (Money (..))
import Support.AppFixtures

import Domain.Asset qualified as Asset


-- | 4 月から耐用年数を 36 か月に改める。
revised
    :: Word64 -> AssetScenario -> BookState -> Either AppError (Committed ReviseEstimateResponse)
revised n a s =
    reviseEstimate
        (envOn n)
        s
        ( ReviseEstimateRequest
            (displayResourceIn (bookAssets s) (asResource a))
            (read "2027-04-01")
            (EstimateRequest 36 0)
            "使用頻度の増加"
        )


depreciate :: Word64 -> Text -> Day -> BookState -> IO BookState
depreciate n period day s =
    committedState
        <$> expectCommitted (runDepreciation (envOn n) s (RunDepreciationRequest period day True))


-- | 予定を含めた償却の合計。
charged :: AssetScenario -> BookState -> Integer
charged a s =
    sum
        [ minor (Asset.chargeAmount charge)
        | Just resource <- [Asset.findResource (asResource a) (bookAssets s)]
        , Just valuation <- [Asset.findValuation (asResource a) (bookAssets s)]
        , charge <- Asset.schedule (bookPolicies s) (bookLedger s) resource valuation
        ]


spec :: Spec
spec = describe "reviseEstimate" $ do
    it "AC-062 FR-AST-006 adds an estimate version from the effective date and keeps the earlier one" $ do
        a <- valued
        s <-
            depreciate 7 "2027-03" (read "2027-03-31")
                =<< depreciate 6 "2027-02" (read "2027-02-28") (asState a)
        c <- expectCommitted (revised 8 a s)
        ( length . Asset.valuationEstimates
                <$> Asset.findValuation (asResource a) (bookAssets (committedState c))
            )
            `shouldBe` Just 2
        _ <-
            expectResolved
                (resolveDecision (bookDecisions (committedState c)) (responseRevisionDecision (committedResponse c)))
        pure ()
    it
        "AS4 AS5 refuses to revise while an earlier month is not depreciated, which would charge more than the cost"
        $ do
            a <- valued
            case revised 6 a (asState a) of
                Left
                    ( Rejected
                            [ BookAssetError (Asset.DepreciationNotPosted i month)
                                , BookAssetError (Asset.DepreciationNotPosted _ next)
                                ]
                        ) ->
                        (i, month, next) `shouldBe` (asResource a, PeriodId "2027-02", PeriodId "2027-03")
                Left other -> expectationFailure (show other)
                Right c -> expectationFailure ("charges in total: " <> show (charged a (committedState c)))
            february <- depreciate 6 "2027-02" (read "2027-02-28") (asState a)
            revised 7 a february `shouldSatisfy` isRejected
    it "AS4 AS5 charges exactly the cost in total, over both estimates" $ do
        a <- valued
        s <-
            depreciate 7 "2027-03" (read "2027-03-31")
                =<< depreciate 6 "2027-02" (read "2027-02-28") (asState a)
        c <- expectCommitted (revised 8 a s)
        charged a (committedState c) `shouldBe` 100000
    it "rejects a non-positive useful life through the domain" $ do
        a <- valued
        let
            s = asState a
        reviseEstimate
            (envOn 6)
            s
            ( ReviseEstimateRequest
                (displayResourceIn (bookAssets s) (asResource a))
                (read "2027-04-01")
                (EstimateRequest 0 0)
                "変更"
            )
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        a <- valued
        let
            s = asState a
        requestErrors
            ( reviseEstimate
                (envOn 6)
                s
                ( ReviseEstimateRequest
                    (displayResourceIn (bookAssets s) (asResource a))
                    (read "2027-04-01")
                    (EstimateRequest 36 0)
                    ""
                )
            )
            `shouldBe` [EmptyReason "reason"]
