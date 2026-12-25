-- | 取引の一括記録の規則（要件 7.1・UX-018）。
module Domain.Book.TransactionServiceSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Domain.Book.Account (AccountId, Side (..))
import Domain.Book.Command (BookCommand (..))
import Domain.Book.TransactionService
import Domain.Clearing (ClearingCommand (..), ClearingInput (..))
import Domain.Fact (FactCommand (..), FactContent (..), FactKind (..), KnowledgeInput (..))
import Domain.Ledger.Journal (LineInput (..))
import Domain.Ledger.JournalEntry (LineId (..))
import Domain.Management.Tags
import Domain.Policy (Treatment (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Money
import Domain.Shared.Validation (toEither)
import Support.Fixtures (mkId, pos, reason)


line :: Side -> AccountId -> Integer -> LineInput
line side account amount = LineInput account Nothing side (pos amount) Nothing Nothing Nothing Nothing emptyLineTags


on :: Day
on = fromGregorian 2027 1 10


transaction :: NonEmpty LineInput -> TransactionInput
transaction inputs =
    TransactionInput {
        transactionKind = Purchase
        , transactionDate = on
        , transactionDescription = "仕入"
        , transactionCounterparty = Nothing
        , transactionLines = inputs
        , transactionTreatment = Expense
        , transactionDecisionReason = Nothing
        , transactionRecordReason = reason "手入力"
        , transactionEvidence = []
        , transactionSettled = []
        , transactionPosted = True
        }


commandsOf :: TransactionInput -> [BookCommand]
commandsOf = toList . recordTransactionCommands ids (KnowledgeInput on Nothing) (declaredUser "owner") on
    where
        ids = TransactionIds (mkId 1) (mkId 2) (mkId 3) (map mkId [10 ..]) (map mkId [20 ..])


factsOf :: TransactionInput -> [FactContent]
factsOf input = [content | WriteFact (RecordFact _ _ _ _ content) <- commandsOf input]


spec :: Spec
spec = describe "UX-018 取引の一括記録" $ do
    it "takes the larger side as the amount of the fact, even when the draft does not balance" $ do
        let
            amount = calculateFactAmount
        amount (line Debit (mkId 101) 700 :| [line Debit (mkId 102) 300, line Credit (mkId 103) 400])
            `shouldBe` Money JPY 1000
        amount (line Credit (mkId 103) (2 ^ (70 :: Int)) :| []) `shouldBe` Money JPY (2 ^ (70 :: Int))
    it "requires a stated reason only when posting without evidence" $
        [ (posted, evidence)
        | posted <- [False, True]
        , evidence <- [False, True]
        , isRecordReasonRequired posted evidence
        ]
            `shouldBe` [(True, False)]
    it "takes the counterparty of the first line only when the transaction names none" $ do
        let
            lines' = (line Debit (mkId 101) 100) {liCounterparty = Just (mkId 201)} :| [line Credit (mkId 103) 100]
        map counterparty (factsOf (transaction lines')) `shouldBe` [Just (mkId 201)]
        map counterparty (factsOf (transaction lines') {transactionCounterparty = Just (mkId 202)})
            `shouldBe` [Just (mkId 202)]
    it "C1 settles once per account, from the lines of this transaction" $ do
        let
            settled =
                [ SettledLine (mkId 301) (LineId (mkId 900) 1) 1 (pos 10)
                , SettledLine (mkId 302) (LineId (mkId 901) 1) 2 (pos 20)
                , SettledLine (mkId 301) (LineId (mkId 902) 2) 1 (pos 30)
                ]
            input =
                (transaction (line Debit (mkId 301) 40 :| [line Debit (mkId 302) 20])) {
                    transactionSettled = settled
                    }
        [ (i, ciAccount c, length (ciAllocations c), ciAppliedOn c)
          | WriteClearing (RecordClearing i c) <- commandsOf input
          ]
            `shouldBe` [(mkId 20, mkId 301, 2, on), (mkId 21, mkId 302, 1, on)]
    it "C1 allows settling only with existing lines of a posted transaction" $ do
        let
            problems posted wanted = either id (const []) (toEither (validateSettledLines posted 2 wanted))
        problems True [1, 2] `shouldBe` []
        problems False [] `shouldBe` []
        problems True [0, 1, 3] `shouldBe` [SettledByUnknownLine 0, SettledByUnknownLine 3]
        problems False [3] `shouldBe` [SettlementRequiresPosting, SettledByUnknownLine 3]
    it "FR-TAX-002 fills in a missing tax amount, keeps a stated one and refuses a negative one" $ do
        let
            tax = LineTax Taxable10 True
        withTaxAmount 11000 (tax Nothing) `shouldBe` Right (tax (Just 1000))
        withTaxAmount 11000 (tax (Just 999)) `shouldBe` Right (tax (Just 999))
        withTaxAmount 11000 (tax (Just 0)) `shouldBe` Right (tax (Just 0))
        withTaxAmount 11000 (tax (Just (-1))) `shouldBe` Left (-1)
