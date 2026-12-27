-- | 仕訳辞書の自己検証と、参照する科目・取引先の検証（MS4）。
module Domain.Master.JournalTemplate.Validation
    ( JournalTemplateContext (..)
    , validateInput
    , validateReferences
    , validateContent
    )
where

import Data.Foldable (toList, traverse_)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account (ChartState, Side (..), SubaccountRequirement (..))
import Domain.Master.Counterparty (CounterpartyState)
import Domain.Master.JournalTemplate.Error
import Domain.Master.JournalTemplate.State
import Domain.Shared.Money (Money (..), functionalMoney, minor, toMoney)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure)

import Domain.Book.Account qualified as Account
import Domain.Master.Counterparty qualified as Counterparty


-- | 明細の参照を検証するための、科目表・取引先の状態と、判断する場面。
data JournalTemplateContext = JournalTemplateContext {
    templateChart :: ChartState
    , templateCounterparties :: CounterpartyState
    , templateOccasion :: Occasion
    }
    deriving stock (Eq, Show)


-- | 入力の自己検証：名称・摘要は空でなく、検索語は空でなく重複せず、借方と貸方の両方がある。
validateInput :: JournalTemplateInput -> Validation [JournalTemplateError] ()
validateInput input =
    check (not (isBlank (jtName input))) BlankJournalTemplateName
        *> check (not (isBlank (jtDescription input))) BlankJournalTemplateDescription
        *> check (not (any isBlank (jtSearchTerms input))) BlankSearchTerm
        *> traverse_ (failure . pure . DuplicateSearchTerm) duplicateTerms
        *> check (any ((== Debit) . tlSide) lines') NoDebitTemplateLine
        *> check (any ((== Credit) . tlSide) lines') NoCreditTemplateLine
        *> check balanced (UnbalancedTemplate (yen debit) (yen credit))
    where
        lines' = toList (jtLines input)
        yen = functionalMoney
        -- 全明細の金額が固定のときだけ、型の時点で貸借を判定する。
        -- 空欄のある型は、記帳のときに金額を入れてから転記で判定する。
        amounts = [(tlSide line, minor (toMoney amount)) | line <- lines', Just amount <- [tlAmount line]]
        debit = sum [n | (Debit, n) <- amounts]
        credit = sum [n | (Credit, n) <- amounts]
        balanced = length amounts /= length lines' || debit == credit
        normalized = [T.toCaseFold (T.strip term) | term <- jtSearchTerms input, not (isBlank term)]
        duplicateTerms =
            Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(term, 1) | term <- normalized]))


{- | 明細の参照が今使えるか（MS4）。明細ごとに誤りを集める。

科目・補助科目・取引先の停止と補助科目の必須化は、登録した後ならいつでもできるので、受け取った記録を断る理由にしない。
使えるかどうかは、辞書から下書きを作るときに確かめる。
-}
validateReferences
    :: JournalTemplateContext -> JournalTemplateInput -> Validation [JournalTemplateError] ()
validateReferences context input =
    traverse_ validateLine (zip [1 ..] (toList (jtLines input)))
    where
        chart = templateChart context
        isRecording = templateOccasion context == Recording
        validateLine (n, line) = accountProblems *> subaccountProblems *> counterpartyProblems
            where
                account = Account.findAccount (tlAccount line) chart
                accountProblems = case account of
                    Nothing -> failure [UnknownAccountOnTemplateLine n (tlAccount line)]
                    Just found
                        | isRecording && Account.status found /= Account.Active ->
                            failure [InactiveAccountOnTemplateLine n (tlAccount line)]
                        | not (Account.postable found) ->
                            failure [AggregateAccountOnTemplateLine n (tlAccount line)]
                        | otherwise -> pure ()
                subaccountProblems = case tlSubaccount line of
                    Just sub -> case Account.findSubaccount (tlAccount line) sub chart of
                        Nothing -> failure [SubaccountMismatchOnTemplateLine n sub (tlAccount line)]
                        Just found
                            | isRecording && Account.subaccountStatus found /= Account.Active ->
                                failure [InactiveSubaccountOnTemplateLine n sub]
                            | otherwise -> pure ()
                    Nothing -> case account of
                        Just found
                            | isRecording && Account.subaccountRequirement found == Required ->
                                failure [RequiredSubaccountMissingOnTemplateLine n (tlAccount line)]
                        _ -> pure ()
                counterpartyProblems = case tlCounterparty line of
                    Nothing -> pure ()
                    Just party ->
                        traverse_
                            (failure . pure . CounterpartyUnavailableOnTemplateLine n party)
                            ( Counterparty.findCounterpartyProblemOn
                                (templateOccasion context)
                                party
                                (templateCounterparties context)
                            )


validateContent
    :: JournalTemplateContext -> JournalTemplateInput -> Validation [JournalTemplateError] ()
validateContent context input = validateInput input *> validateReferences context input
