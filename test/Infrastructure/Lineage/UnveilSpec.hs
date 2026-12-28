-- | 規則に渡した目印を、画面に出す文へ戻す（packages/eyrie/docs/design/08-owl.md 8.11）。
module Infrastructure.Lineage.UnveilSpec (spec) where

import Data.List.NonEmpty (nonEmpty)
import Eyrie (DigestName (..), ValueRef (..), commitId, localStore)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Book (bookCounterparties, bookFacts, bookLedger)
import Infrastructure.Codec.Document (markOf)
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.Unveil
import Support.AppFixtures
import Support.Fixtures
import Support.Lineage


spec :: Spec
spec = describe "Infrastructure.Lineage.Unveil" do
    it "FR-EYR-129 判断した状態の目印を文に戻すと、記録した時の状態と同じになる" $ making \made -> do
        committed <- expectCommitted (recordTransaction (envOn 2) (created made) purchase)
        events <- expectJust "イベント" (nonEmpty (foldr (:) [] (committedEvents committed)))
        written <-
            recordIn (desk made) (localStore (folder made)) (held made) (saying events) >>= expectRight "記録"
        judged <- stateIn written
        wording <- wordingOf written >>= expectRight "文"
        let
            shown = unveil wording judged
            recorded = committedState committed
        -- 規則には、文が渡っていない
        T.pack (show (bookLedger judged)) `shouldSatisfy` T.isInfixOf "sha256/commit"
        bookLedger judged `shouldNotBe` bookLedger recorded
        bookLedger shown `shouldBe` bookLedger recorded
        bookFacts shown `shouldBe` bookFacts recorded
        bookCounterparties shown `shouldBe` bookCounterparties recorded
        T.pack (show shown) `shouldNotSatisfy` T.isInfixOf "sha256/commit"

    it "抹消した値は、読めても見せない。届いていない値を、抹消したとは示さない" do
        commit <- expectJust "名前" (commitId (DigestName "sha256") (BS.replicate 32 7))
        let
            ref = ValueRef commit
            wording =
                wordingFrom
                    (Set.fromList [ref 0, ref 1])
                    (Set.singleton (ref 2))
                    (Map.fromList [(ref 0, "消したはずの文"), (ref 3, "読めた文")])
        unveil wording (map (markOf . ref) [0 .. 4] <> ["ふつうの文字列"])
            `shouldBe` [erasedText, erasedText, missingText, "読めた文", markOf (ref 4), "ふつうの文字列"]
