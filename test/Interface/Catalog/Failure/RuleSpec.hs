-- | 付録 D のエラーコードの表と、規則の名前からコードを引く表が一致する（11.5）。
module Interface.Catalog.Failure.RuleSpec (spec) where

import Data.Data (dataTypeConstrs, dataTypeOf, showConstr)
import Data.Maybe (isNothing)
import Data.Text (Text)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Port.Resolve.Error (RequestError (ClearingRequiresPosted))
import Domain.Ledger.JournalEntry (JournalError (NoDebitLine))
import Domain.Master.Counterparty (CounterpartyProblem (UnknownCounterparty))
import Interface.Catalog.Failure.Rule (findRuleCode, ruleCodes)


-- | 付録 D の表の行：（コード, 名前の並び, 対応する不変条件・要件）。名前の注記（全角括弧）は除く。
appendixRows :: Text -> [(Text, [Text], Text)]
appendixRows document =
    [ (code, map T.strip (T.splitOn "/" (fst (T.breakOn "（" names))), basis)
    | line <- T.lines document
    , "| E-" `T.isPrefixOf` line
    , [code, names, basis] <- [map T.strip (T.splitOn "|" (T.dropAround (== '|') (T.strip line)))]
    ]


spec :: Spec
spec = describe "11.5 付録 D のエラーコード" do
    it "has every code of appendix D, and the first code for a name shared by contexts" do
        rows <-
            appendixRows . TE.decodeUtf8Lenient <$> BS.readFile ("docs" </> "design" </> "appendix-d-errors.md")
        length rows `shouldSatisfy` (> 100)
        let
            expected =
                Map.fromListWith
                    (\_ first -> first)
                    [(name, (code, basis)) | (code, names, basis) <- rows, name <- names]
        ruleCodes `shouldBe` expected
    it "uses each code in one row of appendix D, except for two that are one refusal with two causes" do
        rows <-
            appendixRows . TE.decodeUtf8Lenient <$> BS.readFile ("docs" </> "design" </> "appendix-d-errors.md")
        Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(code, 1) | (code, _, _) <- rows]))
            `shouldBe` ["E-PRS-002", "E-STO-006"]
    it "has a code for every rejection that has its own text" do
        let
            names proxy = map (T.pack . showConstr) (dataTypeConstrs (dataTypeOf proxy))
            own =
                names (ClearingRequiresPosted) <> filter (/= "CounterpartyUnavailableOnLine") (names (NoDebitLine))
        length own `shouldSatisfy` (> 40)
        filter (isNothing . findRuleCode) (own <> names UnknownCounterparty) `shouldBe` []
    it "finds no code for a rule outside appendix D" $
        findRuleCode "BookNotCreated" `shouldBe` Nothing
