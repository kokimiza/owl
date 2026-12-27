module StepSpec (spec) where

import Eyrie.Testing.Order
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

import Data.Map.Strict qualified as Map

import LedgerSteps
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
    where
        one name state = pure <$> commands name state
