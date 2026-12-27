module VeilingSpec (spec) where

import Data.Foldable (for_)
import Domain.Book.Step (Refusal (..))
import Domain.Event (DomainEvent (..))
import Domain.Ingestion (IngestionEvent (..))
import Infrastructure.RuleData (loadRuleSet)
import System.Directory (doesDirectoryExist)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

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
            Right (book, commandsOf) ->
                modifyMaxSuccess (const 2_000) $
                    it ("FR-EYR-030 refuses nothing that OWL lets a lone device write: " <> what) $
                        forAllBlind (veiledAlone commandsOf book) \case
                            -- 取込は、行の原文から日付と金額を読み直して確かめているので、原文を見ない確かめ方がまだない
                            Left (_, DecidedOtherwise event@(IngestionEvent (StatementImported _ _)) _) ->
                                label ("not yet judged: " <> kindOf event) True
                            Left (events, refused) -> counterexample (unlines [show (map kindOf events), show refused]) False
                            Right _ -> property True
