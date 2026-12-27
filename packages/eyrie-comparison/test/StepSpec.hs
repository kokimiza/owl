module StepSpec (spec) where

import Eyrie.Testing.Order
import Infrastructure.RuleData (loadRuleSet)
import System.Directory (doesDirectoryExist)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

import Data.Map.Strict qualified as Map

import AssetSteps
import EvidenceSteps
import JudgementSteps
import LedgerSteps
import ManagementSteps
import StatementSteps
import Steps


spec :: Spec
spec = describe "OWL の判断を eyrie の規則にする" $ case newBook of
    Left why -> it "makes a new book" (expectationFailure why)
    Right base -> do
        -- 片方の順だけで落ちる組は競合になる（設計書 3.7）。どちらの順でも通るなら、同じ状態でなければならない
        modifyMaxSuccess (const 20_000) $
            it "FR-EYR-118 reaches the same state in either order, whenever both orders pass" $
                checkCoverage $
                    forAll (histories one base) \made ->
                        forAllBlind (swapDefects (==) (ruleOf base) (withParents made)) \found ->
                            cover 50 (hasConcurrent made) "some records do not know each other"
                                $ cover 20 (not (null (snd (refusals base made)))) "some record is refused for one written beside it"
                                $ tabulate "records" [show (Map.size made)]
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        it "FR-EYR-118 finds the changes that would be lost if the writers were not kept" $
            expectFailure $
                forAll (histories one base) \made ->
                    forAllBlind (swapDefects (==) (withoutWriters base) (withParents made)) \found ->
                        [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        case ledgerBook of
            Left why -> it "makes a book with a debt and its payment" (expectationFailure why)
            Right ledger ->
                modifyMaxSuccess (const 10_000)
                    $ it
                        "FR-EYR-118 reaches the same state for entries, clearings and closings, whenever both orders pass"
                    $ checkCoverage
                    $ forAll (histories ledgerCommands ledger) \made ->
                        forAllBlind (swapDefects (==) (ruleOf ledger) (withParents made)) \found ->
                            cover 50 (hasConcurrent made) "some records do not know each other"
                                $ cover
                                    10
                                    (not (null (snd (refusals ledger made))))
                                    "some record is refused for one written beside it"
                                $ cover 5 (hasClose made) "some month is closed"
                                $ cover 10 (hasClearing made) "something is cleared"
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        case judgementBook of
            Left why -> it "makes a book with a fact" (expectationFailure why)
            Right book ->
                modifyMaxSuccess (const 10_000)
                    $ it
                        "FR-EYR-118 reaches the same state for decisions, assessments and policies, whenever both orders pass"
                    $ checkCoverage
                    $ forAll (histories judgementCommands book) \made ->
                        forAllBlind (swapDefects (==) (ruleOf book) (withParents made)) \found ->
                            cover 10 (not (null (snd (refusals book made)))) "some record is refused for one written beside it"
                                $ cover 30 (hasConfirmed made) "some decision is confirmed"
                                $ cover 30 (hasPolicy made) "some policy is adopted"
                                $ cover 30 (hasAssessment made) "something is assessed"
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        rules <- runIO bundled
        case evidenceBook rules of
            Left why -> it "makes a book with facts and evidence" (expectationFailure why)
            Right book ->
                modifyMaxSuccess (const 10_000)
                    $ it
                        "FR-EYR-118 reaches the same state for facts, evidence and its preservation, whenever both orders pass"
                    $ checkCoverage
                    $ forAll (histories evidenceCommands book) \made ->
                        forAllBlind (swapDefects (==) (ruleOf book) (withParents made)) \found ->
                            cover 10 (not (null (snd (refusals book made)))) "some record is refused for one written beside it"
                                $ cover 30 (hasFact made) "some fact is written"
                                $ cover 30 (hasEvidence made) "some evidence is written"
                                $ cover 20 (hasAssessed made) "some preservation is assessed"
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        case statementBook of
            Left why -> it "makes a book with a statement" (expectationFailure why)
            Right book ->
                modifyMaxSuccess (const 10_000)
                    $ it
                        "FR-EYR-118 reaches the same state for statements and reconciliations, whenever both orders pass"
                    $ checkCoverage
                    $ forAll (histories statementCommands book) \made ->
                        forAllBlind (swapDefects (==) (ruleOf book) (withParents made)) \found ->
                            cover 10 (not (null (snd (refusals book made)))) "some record is refused for one written beside it"
                                $ cover 30 (hasImport made) "some statement is imported"
                                $ cover 5 (hasOverlap made) "one movement is imported twice, unknown to each other"
                                $ cover 20 (hasHandled made) "some row is handled"
                                $ cover 10 (hasConfirmedReconciliation made) "some reconciliation is confirmed"
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        case assetBook of
            Left why -> it "makes a book with an asset" (expectationFailure why)
            Right book ->
                modifyMaxSuccess (const 10_000) $
                    it "FR-EYR-118 reaches the same state for fixed assets, whenever both orders pass" $
                        checkCoverage $
                            forAll (histories assetCommands book) \made ->
                                forAllBlind (swapDefects (==) (ruleOf book) (withParents made)) \found ->
                                    cover 10 (not (null (snd (refusals book made)))) "some record is refused for one written beside it"
                                        $ cover 40 (hasDepreciation made) "some month is depreciated"
                                        $ cover 5 (hasRevision made) "some estimate is revised"
                                        $ cover 5 (hasDisposal made) "some asset is disposed of"
                                        $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
        case managementBook of
            Left why -> it "makes a book with masters and recurring transactions" (expectationFailure why)
            Right book ->
                modifyMaxSuccess (const 10_000)
                    $ it
                        "FR-EYR-118 reaches the same state for masters and management accounting, whenever both orders pass"
                    $ checkCoverage
                    $ forAll (histories managementCommands book) \made ->
                        forAllBlind (swapDefects (==) (ruleOf book) (withParents made)) \found ->
                            cover 10 (not (null (snd (refusals book made)))) "some record is refused for one written beside it"
                                $ cover 30 (hasOccurrence made) "some occurrence is drafted"
                                $ cover 10 (hasTakedown made) "some reversal is drafted"
                                $ cover 10 (hasReassignment made) "some line is reassigned"
                                $ cover
                                    2
                                    (hasReassignment made && hasReversal made)
                                    "an entry is reversed and a line of it reassigned"
                                $ [(firstOne d, secondOne d) | d <- found, bothPass d] === []
    where
        -- パッケージのフォルダからも、リポジトリの根からも動かす
        bundled = do
            here <- doesDirectoryExist "rules/jp"
            loadRuleSet (if here then "rules/jp" else "../../rules/jp")
                >>= either (fail . ("bundled rules: " <>) . show) pure
        one name state = pure <$> commands name state
