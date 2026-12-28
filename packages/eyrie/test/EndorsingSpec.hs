-- | 誰の裏書きを、何に数えるか（設計書 11.3）。
module EndorsingSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Definition
import Eyrie
import Eyrie.Judge (isServed)
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


-- 1 は、どの場面でも、2 を知らずに deputy を止める founder の記録
spec :: Spec
spec = describe "裏書きに数えるもの" do
    let
        a = founder origin
        b = deputy origin
        c = clerk origin
        stopping = control 1 origin a (Revoke b)
        written = entry 2 origin b [Deposit 1 1 5]
        device = Enrol (Enrolment (Set.fromList [Write]) Nothing ItsSignature)
        enrolling = control 2 origin b device
        onto i parent who = entry i (sampleId parent) who [Deposit 1 1 5]
        managing i parent who = controls i (sampleId parent) who []
        ofSecond ws = lookup 2 <$> verdicts ws
        verdicts ws = do
            now <- evaluation <$> receive ws (founding origin)
            e <- oneByOne ws (founding origin)
            judgements e `shouldBe` judgements now
            pure [(i, verdictOf j) | i <- [1 .. 9 :: Int], Just j <- [judgementOf now (sampleId i)]]

    it "FR-EYR-116 ふつうの記録は、書く権限のある別の端末の記録が裏書きする" do
        ofSecond [stopping, written] `shouldReturn` Just Beyond
        ofSecond [stopping, written, onto 3 2 c] `shouldReturn` Just In

    it "FR-EYR-116 閲覧だけの端末と、止められた端末の記録は、裏書きにならない" do
        let
            viewer = Principal (sampleId 4) 0
            admitting = control 4 origin a (Enrol (Enrolment Set.empty Nothing ItsSignature))
            both = Merge (Set.fromList [sampleId 2, sampleId 4])
            viewing =
                Recorded
                    (Footprint (sampleId 6) (Events (sampleId 5) (signedAs viewer [(viewer, [])]) Map.empty))
                    []
        ofSecond [stopping, written, admitting, Recorded (Footprint (sampleId 5) both) [], viewing]
            `shouldReturn` Just Beyond
        ofSecond [stopping, written, control 3 origin a (Revoke c), onto 4 2 c] `shouldReturn` Just Beyond

    it "FR-EYR-116 書く権限を取り上げられた端末の記録は、取り上げた者が知っていたときだけ数える" do
        let
            lowering i parent = control i parent a (Withdraw c (Set.singleton Write))
        ofSecond [stopping, written, lowering 3 origin, onto 4 2 c] `shouldReturn` Just Beyond
        ofSecond [stopping, written, onto 3 2 c, lowering 4 (sampleId 3)] `shouldReturn` Just In

    it "FR-EYR-116 登録は、記録を積んだだけでは裏書きされない。管理する権限を使った記録だけを数える" do
        ofSecond [stopping, enrolling, onto 3 2 c] `shouldReturn` Just Beyond
        ofSecond [stopping, enrolling, onto 3 2 a] `shouldReturn` Just Beyond
        ofSecond [stopping, enrolling, managing 3 2 a] `shouldReturn` Just In
        -- 止められた本人が書いても数えない
        ofSecond [stopping, enrolling, managing 3 2 b] `shouldReturn` Just Beyond

    it "FR-EYR-116 登録の上に積まれた記録の裏書きは、登録の下にある、ふつうの記録には届く" do
        let
            enrolment = control 3 (sampleId 2) b device
        verdicts [stopping, written, enrolment, onto 4 3 c]
            `shouldReturn` [(1, In), (2, In), (3, Beyond), (4, In)]

    it "FR-EYR-116 失効させた者が知っていた登録は、裏書きがなくても残る" $
        verdicts [control 1 origin b device, control 2 (sampleId 1) a (Revoke b)]
            `shouldReturn` [(1, In), (2, In)]

    describe "FR-MEM-003 記録を渡してよい相手" do
        let
            servedAfter p ws = (`isServed` p) . evaluation <$> receive ws (founding origin)
            newcomer = Principal (sampleId 2) 0
        it "有効な主体には渡し、どの分岐でも失効していれば、渡さない" do
            servedAfter b [written] `shouldReturn` True
            servedAfter b [stopping, written] `shouldReturn` False
            servedAfter b [stopping, control 3 origin b (Revoke a)] `shouldReturn` False
            servedAfter a [stopping, control 3 origin b (Revoke a)] `shouldReturn` False
        it "登録が採用されていない主体と、信頼を失った主体が登録した主体には、渡さない" do
            servedAfter newcomer [enrolling] `shouldReturn` True
            servedAfter newcomer [refusedByRule (sampleId 2) [(0, device)]] `shouldReturn` False
            servedAfter newcomer [stopping, enrolling] `shouldReturn` False
            servedAfter newcomer [stopping, enrolling, managing 3 2 a] `shouldReturn` False
            servedAfter newcomer [enrolling, control 3 (sampleId 2) a (Revoke b)] `shouldReturn` True
        it "一度だけ使える主体には、使い切った後は渡さない" do
            servedAfter (reserve origin) [written] `shouldReturn` True
            servedAfter (reserve origin) [recovery 3 origin (reserve origin) (sampleKey 2) []]
                `shouldReturn` False
        it "知らない主体には渡さない" $ servedAfter (Principal (sampleId 7) 0) [written] `shouldReturn` False

    it "FR-EYR-053 解決する権限がなければ、解決を受け入れない" do
        let
            apart = [entry 1 origin a [Withdrawal 0 0 60], entry 2 origin b [Withdrawal 0 0 70]]
            solving who = apart <> [resolutionOf 3 [1, 2] [2] who]
            forbidding = bank {powers = (powers bank) {mayResolve = \_ signed -> author signed /= c}}
            judgedBy rules ws = do
                let
                    fetch = reads' (bodiesOf (founding origin : ws))
                begin' <- either (fail . show) pure =<< evaluate rules fetch (footprint (founding origin))
                now <- evaluation <$> advance rules fetch (map footprint ws) begin'
                pure (judgementOf now (sampleId 3))
        judgedBy forbidding (solving a) `shouldReturn` Just Adopted
        judgedBy forbidding (solving c) `shouldReturn` Just (Unauthorised (pure ResolutionRefused))
        judgedBy bank (solving c) `shouldReturn` Just Adopted
