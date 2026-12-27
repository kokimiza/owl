module VeilingSpec (spec) where

import Data.Foldable (for_)
import Eyrie.Testing.Order
import Infrastructure.RuleData (loadRuleSet)
import System.Directory (doesDirectoryExist)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

import Data.Map.Strict qualified as Map

import AgreementSteps
import AssetSteps
import EvidenceSteps
import JudgementSteps
import LedgerSteps
import ManagementSteps
import StatementSteps
import Steps
import Veiling


spec :: Spec
spec = describe "抹消できる値の中身を見ない規則" do
    jp <- runIO do
        here <- doesDirectoryExist "rules/jp"
        loadRuleSet (if here then "rules/jp" else "../../rules/jp") >>= either (fail . show) pure
    for_
        [ ("settings", (,\name state -> pure <$> commands name state) <$> newBook)
        , ("ledger", (,ledgerCommands) <$> ledgerBook)
        , ("decisions", (,judgementCommands) <$> judgementBook)
        , ("evidence", (,evidenceCommands) <$> evidenceBook jp)
        , ("statements", (,statementCommands) <$> statementBook)
        , ("assets", (,assetCommands) <$> assetBook)
        , ("management", (,managementCommands) <$> managementBook)
        , ("contracts and taxes", agreementBook jp)
        ]
        \(what, made) -> case made of
            Left why -> it ("makes the book of " <> what) (expectationFailure why)
            Right (book, commandsOf) -> do
                modifyMaxSuccess (const 1_000) $
                    it ("FR-EYR-118 reaches one state in either order, whenever both orders pass: " <> what) $
                        checkCoverage $
                            forAllBlind (histories commandsOf book) \plain ->
                                case Map.traverseWithKey veiled plain of
                                    Left why -> counterexample why False
                                    Right hidden -> forAllBlind (swapDefects (==) mempty (ruleOf book) (withParents hidden)) \found ->
                                        cover 50 (hasConcurrent hidden) "some records do not know each other" $
                                            [(firstOne d, secondOne d) | d <- found, bothPass d] === []
                modifyMaxSuccess (const 2_000) $
                    it ("FR-EYR-030 refuses nothing that OWL lets a lone device write: " <> what) $
                        forAllBlind (veiledAlone commandsOf book) \case
                            Left (events, refused) -> counterexample (unlines [show (map kindOf events), show refused]) False
                            Right _ -> property True
    where
        veiled name written = (\events -> written {wrote = events}) <$> veil name (wrote written)
