{- | 返済の条件を記録するコマンドの構文（@owl contract terms|amend|prepay|settle|match|unmatch|accrue|state-schedule|withdraw-schedule@、設計書 6.34）。

利息の計算の約束と繰上返済の扱いには既定値がない（DEC-045）。足りなければ受け付けない。
-}
module Interface.Cli.Loan
    ( LoanAction (..)
    , Attempt (..)
    , loanCommand
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (partition)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (catMaybes, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Contract.AccrueInterest (AccrueInterestRequest (..))
import Application.Port.Contract.AgreeTerms (AgreeTermsRequest (..))
import Application.Port.Contract.AmendTerms (AmendTermsRequest (..))
import Application.Port.Contract.MatchPayment (MatchPaymentRequest (..))
import Application.Port.Contract.RecordPrepayment (RecordPrepaymentRequest (..))
import Application.Port.Contract.SettlePayment (AmountPaid (..), SettlePaymentRequest (..))
import Application.Port.Contract.SettlementInput (BasisChoice (..))
import Application.Port.Contract.TermsInput
import Application.Port.Contract.UnmatchPayment (UnmatchPaymentRequest (..))
import Application.Port.Contract.WithdrawCounterpartySchedule
    ( WithdrawCounterpartyScheduleRequest (..)
    )
import Domain.Contract.Schedule
import Interface.Cli.Args
import Interface.Cli.Loan.Parser


data LoanAction
    = AgreeTermsAction AgreeTermsRequest
    | AmendTermsAction AmendTermsRequest
    | RecordPrepaymentAction RecordPrepaymentRequest
    | SettlePaymentAction SettlePaymentRequest
    | MatchPaymentAction MatchPaymentRequest
    | UnmatchPaymentAction UnmatchPaymentRequest
    | AccrueInterestAction AccrueInterestRequest
    | -- | 契約・証憑・作られた日・予定表のファイル
      StateScheduleAction Text Text Day FilePath
    | WithdrawScheduleAction WithdrawCounterpartyScheduleRequest
    deriving stock (Eq, Show)


-- | 記録するか、記録した場合の予定を見るだけか。
data Attempt = Record | DryRun
    deriving stock (Eq, Show)


-- | 契約のサブコマンドのうち、返済の条件に関わるもの。ほかのサブコマンドなら外側が 'Nothing'。
loanCommand :: [String] -> Maybe (Maybe (FilePath, (Attempt, LoanAction)))
loanCommand = \case
    "terms" : rest -> Just (attempted terms rest)
    "amend" : rest -> Just (attempted amend rest)
    "prepay" : rest -> Just (attempted prepay rest)
    "settle" : rest -> Just (attempted settle rest)
    "match" : rest -> Just (attempted match rest)
    "unmatch" : rest -> Just (attempted unmatch rest)
    "accrue" : rest -> Just (attempted accrue rest)
    "state-schedule" : rest -> Just (attempted stateSchedule rest)
    "withdraw-schedule" : rest -> Just (attempted withdrawSchedule rest)
    _ -> Nothing
    where
        attempted form args = case partition (== "--dry-run") args of
            ([], rest) -> fmap (Record,) <$> form rest
            ([_], rest) -> fmap (DryRun,) <$> form rest
            _ -> Nothing


terms :: [String] -> Maybe (FilePath, LoanAction)
terms args = do
    (book, a) <-
        parsed
            ["--lent", "--borrowed", "--carried-in"]
            []
            ( ["--principal", "--date", "--rate", "--repay", "--same-as", "--interest"]
                <> dueOptions
                <> countingOptions
            )
            args
    [contract] <- Just (positional a)
    direction <- case (flag "--lent" a, flag "--borrowed" a) of
        (True, False) -> Just Lent
        (False, True) -> Just Borrowed
        _ -> Nothing
    start <- day "--date" a
    amount <- number "--principal" a
    rate <- percentage =<< lookup "--rate" (valued a)
    method <- repaymentOf =<< lookup "--repay" (valued a)
    rule <- dueDateRule a
    convention <- case text "--same-as" a of
        Just source -> do
            guard (not (any (`given` a) ("--interest" : countingOptions)))
            pure (CopiedConvention source)
        Nothing -> do
            (count, roundingMethod) <- counting a
            whenPaid <- choice "--interest" [("arrears", InArrears), ("advance", InAdvance)] a
            pure (StatedConvention (InterestConvention count whenPaid roundingMethod))
    pure
        ( book
        , AgreeTermsAction . AgreeTermsRequest (T.pack contract) $
            TermsInput {
                tiSide = direction
                , tiCarriedIn = flag "--carried-in" a
                , tiOpeningOn = start
                , tiPrincipal = amount
                , tiRate = rate
                , tiRepayment = method
                , tiDueDates = rule
                , tiConvention = convention
                }
        )


-- | 一度に変えるのは一種類。組で決まる条件（期日・利息の数え方）は組のまま入れる。
amend :: [String] -> Maybe (FilePath, LoanAction)
amend args = do
    (book, a) <-
        parsed [] [] (["--on", "--reason", "--rate", "--repay"] <> dueOptions <> countingOptions) args
    [contract] <- Just (positional a)
    on <- day "--on" a
    reason <- required "--reason" a
    let
        groups = [["--rate"], ["--repay"], dueOptions, countingOptions]
    [_] <- Just (filter (any (`given` a)) groups)
    changed <-
        (NewRate <$> (percentage =<< lookup "--rate" (valued a)))
            <|> (NewRepayment <$> (repaymentOf =<< lookup "--repay" (valued a)))
            <|> (NewDueDates <$> dueDateRule a)
            <|> (uncurry NewInterest <$> counting a)
    pure (book, AmendTermsAction (AmendTermsRequest (T.pack contract) on changed reason))


prepay :: [String] -> Maybe (FilePath, LoanAction)
prepay args = do
    (book, a) <-
        parsed
            ["--keep-payment"]
            []
            ["--on", "--amount", "--reduce-payment-to", "--pay-interest", "--reason"]
            args
    [contract] <- Just (positional a)
    on <- day "--on" a
    amount <- number "--amount" a
    reduced <- traverse readMaybe (lookup "--reduce-payment-to" (valued a))
    guard (flag "--keep-payment" a == isNothing reduced)
    whenPaid <- choice "--pay-interest" [("now", PayWithPrepayment), ("next-due", PayOnNextDue)] a
    reason <- required "--reason" a
    pure
        ( book
        , RecordPrepaymentAction (RecordPrepaymentRequest (T.pack contract) on amount reduced whenPaid reason)
        )


-- | 予定の回から、仕訳の候補と対応付けを作る。内訳を書くときは、その根拠も書く。
settle :: [String] -> Maybe (FilePath, LoanAction)
settle args = do
    (book, a) <-
        parsed
            ["--as-contracted"]
            []
            ( [ "--payment"
              , "--on"
              , "--money"
              , "--fees-account"
              , "--interest-account"
              , "--principal-account"
              , "--amount"
              , "--agreed"
              , "--description"
              ]
                <> map fst purposes
            )
            args
    [contract] <- Just (positional a)
    key <- paymentKey a
    on <- day "--on" a
    money <- required "--money" a
    parts <- catMaybes <$> traverse (\(name, purpose) -> optionalNumber (purpose,) name a) purposes
    amount <- case (nonEmpty parts, lookup "--amount" (valued a), basisOf a) of
        (Nothing, Nothing, Nothing) -> Just AllOwed
        (Nothing, Just _, Nothing) -> PartOwed <$> number "--amount" a
        (Just itemized, Nothing, Just basis) -> Just (Itemized itemized basis)
        _ -> Nothing
    pure
        ( book
        , SettlePaymentAction
            SettlePaymentRequest {
                spContract = T.pack contract
                , spPayment = key
                , spPaidOn = on
                , spMoneyAccount = money
                , spAccounts =
                    [ (purpose, account)
                    | (name, purpose) <- purposes
                    , Just account <- [text (name <> "-account") a]
                    ]
                , spAmount = amount
                , spDescription = text "--description" a
                }
        )


-- | 記録済みの仕訳を、予定の回に対応付ける。明細は @番号=金額@ で指す。
match :: [String] -> Maybe (FilePath, LoanAction)
match args = do
    (book, a) <-
        parsed ["--as-contracted", "--by-law"] (map fst purposes) ["--payment", "--entry", "--agreed"] args
    [contract] <- Just (positional a)
    key <- paymentKey a
    entry <- required "--entry" a
    parts <-
        traverse
            (\(purpose, word) -> (\(line, amount) -> (purpose, line, amount)) <$> lineAmount word)
            [(purpose, T.unpack word) | (name, purpose) <- purposes, word <- many name a]
    basis <- case (null parts, flag "--by-law" a, basisOf a) of
        (True, False, Nothing) -> Just ContractTerms
        (False, True, Nothing) -> Just LegalOrder
        (False, False, Just basis) -> Just basis
        _ -> Nothing
    pure (book, MatchPaymentAction (MatchPaymentRequest (T.pack contract) key entry parts basis))
    where
        lineAmount word = case break (== '=') word of
            (line, '=' : amount) -> (,) <$> readMaybe line <*> readMaybe amount
            _ -> Nothing


unmatch :: [String] -> Maybe (FilePath, LoanAction)
unmatch args = do
    (book, a) <- parsed [] [] ["--payment", "--entry", "--reason"] args
    [contract] <- Just (positional a)
    key <- paymentKey a
    entry <- required "--entry" a
    reason <- required "--reason" a
    pure (book, UnmatchPaymentAction (UnmatchPaymentRequest (T.pack contract) key entry reason))


-- | 指定した日までの利息の見越し・繰延べ。
accrue :: [String] -> Maybe (FilePath, LoanAction)
accrue args = do
    (book, a) <-
        parsed
            []
            []
            ["--through", "--interest-account", "--balance-account", "--reverse-on", "--description"]
            args
    [contract] <- Just (positional a)
    through <- day "--through" a
    interest' <- required "--interest-account" a
    balance <- required "--balance-account" a
    reverseOn <- optionalDay "--reverse-on" a
    pure
        ( book
        , AccrueInterestAction
            (AccrueInterestRequest (T.pack contract) through interest' balance reverseOn (text "--description" a))
        )


-- | 相手方の返済予定表。金額は、書類から写したファイルで渡す。
stateSchedule :: [String] -> Maybe (FilePath, LoanAction)
stateSchedule args = do
    (book, a) <- parsed [] [] ["--evidence", "--on", "--file"] args
    [contract] <- Just (positional a)
    action <-
        StateScheduleAction (T.pack contract)
            <$> required "--evidence" a
            <*> day "--on" a
            <*> lookup "--file" (valued a)
    pure (book, action)


withdrawSchedule :: [String] -> Maybe (FilePath, LoanAction)
withdrawSchedule args = do
    (book, a) <- parsed [] [] ["--number", "--reason"] args
    [contract] <- Just (positional a)
    request <-
        WithdrawCounterpartyScheduleRequest (T.pack contract)
            <$> number "--number" a
            <*> required "--reason" a
    pure (book, WithdrawScheduleAction request)


-- | 回の指し方：番号、先払いの利息を実行日に払う回（@start@）、何件目の変更による繰上返済か（@prepay:N@）。
paymentKey :: Args -> Maybe LineKey
paymentKey a =
    lookup "--payment" (valued a) >>= \case
        "start" -> Just OpeningInterest
        word -> case break (== ':') word of
            ("prepay", ':' : n) -> PrepaymentLine <$> readMaybe n
            _ -> Installment <$> readMaybe word
