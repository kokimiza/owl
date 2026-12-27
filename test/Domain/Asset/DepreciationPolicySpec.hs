-- | 償却の端数処理は、見積りを決めた時ではなく、償却する日に適用される方針に従う（設計書 6.15.2）。
module Domain.Asset.DepreciationPolicySpec (spec) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec hiding (before)
import Test.QuickCheck (Gen, checkCoverage, choose, chooseInteger, cover, elements, forAll, oneof)

import Data.Map.Strict qualified as Map

import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Env
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Port.Asset.RunDepreciation
import Application.Port.Policy.AdoptPolicyVersion
import Application.Port.Resolve.Reference (resolveDecision)
import Domain.Asset.Depreciation (ChargeBasis (..), ScheduledCharge (..), plannedCharges)
import Domain.Book
import Domain.Shared.Id (PolicyRef (..))
import Domain.Shared.Money
    ( RoundingMethod (..)
    , RoundingResult (..)
    , functionalMoney
    , minor
    , toMoney
    )
import Support.AppFixtures
import Support.Fixtures (expectJust)

import Domain.Asset qualified as Asset
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


adopted :: Word64 -> RoundingMethod -> Day -> BookState -> IO BookState
adopted n rounding day state =
    committedState
        <$> expectCommitted
            ( adoptPolicyVersion
                (envOn n)
                state
                (AdoptPolicyVersionRequest Prospective day (Just rounding) Nothing "端数処理の見直し")
            )


-- | 償却して転記し、償却額・従った方針の版・使った端数処理を返す。
depreciated
    :: Word64
    -> Text
    -> Day
    -> BookState
    -> IO (BookState, Maybe (Integer, Maybe Integer, Maybe RoundingMethod))
depreciated n period day state = do
    c <- expectCommitted (runDepreciation (envOn n) state (RunDepreciationRequest period day True))
    let
        changed = committedState c
    case responseDepreciations (committedResponse c) of
        [charged] -> do
            i <- expectResolved (resolveDecision (bookDecisions changed) (depreciationDecision charged))
            pure (changed, charge =<< Decision.findDecision i (bookDecisions changed))
        other -> fail ("expected one depreciation, got " <> show (length other))
    where
        charge decision = do
            calculation <- Decision.inputCalculation (Decision.decisionInput decision)
            pure
                ( minor (Decision.calculationResult calculation)
                , (\(PolicyRef _ version) -> version) <$> Decision.decisionPolicy decision
                , method <$> Decision.calculationRounding calculation
                )


endOfFebruary, endOfMarch :: Day
endOfFebruary = fromGregorian 2027 2 28
endOfMarch = fromGregorian 2027 3 31


-- 取得原価 100,000 円・60 か月。2 月は 1,666 円（切捨て）。3 月の正確な額は 98,334 / 59 = 1,666.67… 円
spec :: Spec
spec = describe "FR-AST-008 FR-POL-004 償却の端数処理と方針の変更" $ do
    it "見積りを改めなくても、新しい方針の適用後の償却は新しい端数処理で計算し、記録した版と一致する" $ do
        a <- valued
        (february, first) <- depreciated 6 "2027-02" endOfFebruary (asState a)
        first `shouldBe` Just (1666, Just 1, Just Down)
        changed <- adopted 7 HalfUp (fromGregorian 2027 3 1) february
        (_, second) <- depreciated 8 "2027-03" endOfMarch changed
        second `shouldBe` Just (1667, Just 2, Just HalfUp)
    it "償却する日が適用開始日の当日なら新しい方針、前日なら前の方針に従う" $ do
        a <- valued
        (february, _) <- depreciated 6 "2027-02" endOfFebruary (asState a)
        onTheDay <- adopted 7 HalfUp endOfMarch february
        (_, new) <- depreciated 8 "2027-03" endOfMarch onTheDay
        new `shouldBe` Just (1667, Just 2, Just HalfUp)
        nextDay <- adopted 7 HalfUp (fromGregorian 2027 4 1) february
        (_, old) <- depreciated 8 "2027-03" endOfMarch nextDay
        old `shouldBe` Just (1666, Just 1, Just Down)
    it "月の途中で方針が変わる月は、月末ではなく実際に償却する日の方針に従う" $ do
        a <- valued
        (february, _) <- depreciated 6 "2027-02" endOfFebruary (asState a)
        changed <- adopted 7 HalfUp (fromGregorian 2027 3 15) february
        -- まだ償却していない月の予定は、月末に償却するものとして示す
        planned <- plan a changed
        fmap snd (listToMaybe (drop 1 planned)) `shouldBe` Just (Just HalfUp)
        (_, early) <- depreciated 8 "2027-03" (fromGregorian 2027 3 10) changed
        early `shouldBe` Just (1666, Just 1, Just Down)
    it "FR-AST-009 さかのぼる方針を採用しても転記済みの償却は変えず、これからの月だけを計算し直して合計を保つ" $ do
        a <- valued
        (february, _) <- depreciated 6 "2027-02" endOfFebruary (asState a)
        before <- plan a february
        changed <- adopted 7 HalfUp (fromGregorian 2027 2 1) february
        revised <- plan a changed
        map fst (take 3 before) `shouldBe` [1666, 1666, 1666]
        map fst (take 3 revised) `shouldBe` [1666, 1667, 1667]
        -- 転記済みの月は計算し直さず、残りの月だけに計算過程がある
        map snd (take 3 revised) `shouldBe` [Nothing, Just HalfUp, Just HalfUp]
        sum (map fst revised) `shouldBe` 100000
        postedAmounts changed `shouldBe` postedAmounts february
    it "予定に示す額と、実際に償却した額が、方針の変更をはさんでも同じになる" $ do
        a <- valued
        (february, _) <- depreciated 6 "2027-02" endOfFebruary (asState a)
        changed <- adopted 7 HalfUp (fromGregorian 2027 3 1) february
        planned <- plan a changed
        (march, charged) <- depreciated 8 "2027-03" endOfMarch changed
        done <- plan a march
        (\(amount, _, _) -> amount) <$> charged `shouldBe` fst <$> listToMaybe (drop 1 planned)
        map fst done `shouldBe` map fst planned
    it "P-15 AS4 途中までを別の端数処理で転記していても、償却の合計は償却対象額と一致し、転記済みの額を変えない" $
        checkCoverage $
            forAll changedMidway $ \(base, residual, life, count, old, new) ->
                let
                    start = fromGregorian 2027 1 1
                    money = functionalMoney
                    planned basis = plannedCharges basis start (money base) (money residual) life
                    amounts = map (minor . chargeAmount)
                    earlier = take count (planned (ChargeBasis (const old) Map.empty))
                    posted = Map.fromList [(chargeMonth c, minor (chargeAmount c)) | c <- earlier]
                    later = planned (ChargeBasis (const new) posted)
                    unchanged = planned (ChargeBasis (const old) Map.empty)
                in
                    cover 20 (count > 0 && count < life) "posted partway"
                        $ cover 5 (amounts later /= amounts unchanged) "the new rounding changes some month"
                        $ amounts (take count later) == amounts earlier
                            && sum (amounts later) == base - residual
                            && all ((>= 0) . minor . chargeAmount) later
    where
        plan a state = do
            valuation <- expectJust "a valuation" (Asset.findValuation (asResource a) (bookAssets state))
            resource <- expectJust "a resource" (Asset.findResource (asResource a) (bookAssets state))
            pure
                [ (minor (chargeAmount c), method <$> (Decision.calculationRounding =<< chargeCalculation c))
                | c <- Asset.schedule (bookPolicies state) (bookLedger state) resource valuation
                ]
        postedAmounts state =
            [ (Journal.entryId entry, map (minor . toMoney . Journal.lineAmount) (Journal.journalLines entry))
            | entry <- Journal.findPostedEntries (bookLedger state)
            ]


-- | 取得原価・残存価額・耐用月数・転記済みの月数・前の端数処理・新しい端数処理。
changedMidway :: Gen (Integer, Integer, Int, Int, RoundingMethod, RoundingMethod)
changedMidway = do
    base <- oneof [chooseInteger (0, 1_000), chooseInteger (0, 10 ^ (12 :: Int))]
    residual <- chooseInteger (0, base)
    life <- choose (1, 120)
    count <- choose (0, life)
    old <- elements [Down, Up, HalfUp, HalfEven]
    new <- elements [Down, Up, HalfUp, HalfEven]
    pure (base, residual, life, count, old, new)
