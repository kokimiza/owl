-- | 定期取引と期首の取崩しの構文。
module Interface.Cli.Operation.Recurring
    ( recurringOperation
    , reversalOperation
    )
where

import Text.Read (readMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Management.ChangeRecurringAmount (ChangeRecurringAmountRequest (..))
import Application.Port.Management.DraftDueOccurrences (DraftDueOccurrencesRequest (..))
import Application.Port.Management.DraftOccurrence (DraftOccurrenceRequest (..))
import Application.Port.Management.DraftReversal (DraftReversalRequest (..))
import Application.Port.Management.RegisterRecurring (RegisterRecurringRequest (..))
import Application.Port.Management.StopRecurring (StopRecurringRequest (..))
import Application.Port.Management.WithdrawReversal (WithdrawReversalRequest (..))
import Domain.Management (DayOfMonth (..), Schedule (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | @owl recurring add|change-amount|stop|draft …@（FR-MGT-003）。下書きまでを作り、確定は @owl post@ で行う。
recurringOperation :: [String] -> Maybe (FilePath, Operation)
recurringOperation = \case
    "add" : args -> do
        (book, a) <-
            parsed
                []
                ["--line", "--amount"]
                ["--desc", "--every", "--day", "--month", "--from", "--to", "--template", "--contract"]
                args
        [] <- Just (positional a)
        on <-
            lookup "--day" (valued a) >>= \case
                "month-end" -> Just EndOfMonth
                word -> MonthDay <$> readMaybe word
        schedule <- case (lookup "--every" (valued a), lookup "--month" (valued a)) of
            (Just "month", Nothing) -> Just (Monthly on)
            (Just "year", Just month) -> (`Yearly` on) <$> readMaybe month
            _ -> Nothing
        source <- case (text "--template" a, many "--line" a) of
            (Just template, []) -> Just (Left template)
            (Nothing, given) -> Right <$> (traverse templateLineOf given >>= NE.nonEmpty)
            _ -> Nothing
        request <-
            RegisterRecurringRequest
                <$> required "--desc" a
                <*> pure source
                <*> pure schedule
                <*> traverse lineAmountOf (many "--amount" a)
                <*> day "--from" a
                <*> optionalDay "--to" a
                <*> pure (text "--contract" a)
        pure (book, OnRecurring (RegisterRecurringOp request))
    "change-amount" : args -> do
        (book, a) <- parsed [] ["--amount"] ["--from", "--reason"] args
        [recurring] <- Just (positional a)
        amounts@(_ : _) <- traverse lineAmountOf (many "--amount" a)
        from <- day "--from" a
        (book,)
            . OnRecurring
            . ChangeRecurringAmountOp
            . ChangeRecurringAmountRequest (T.pack recurring) from amounts
            <$> required "--reason" a
    "stop" : args -> do
        (book, a) <- parsed [] [] ["--from", "--reason"] args
        [recurring] <- Just (positional a)
        from <- day "--from" a
        (book,) . OnRecurring . StopRecurringOp . StopRecurringRequest (T.pack recurring) from
            <$> required "--reason" a
    "draft" : args -> do
        (book, a) <- parsed ["--due"] ["--amount"] ["--on", "--through"] args
        amounts <- traverse lineAmountOf (many "--amount" a)
        case (flag "--due" a, positional a, lookup "--on" (valued a), lookup "--through" (valued a)) of
            (True, [], Nothing, _)
                | null amounts ->
                    (book,) . OnRecurring . DraftDueOccurrencesOp . DraftDueOccurrencesRequest
                        <$> optionalDay "--through" a
            (False, [recurring], Just _, Nothing) -> do
                on <- day "--on" a
                pure (book, OnRecurring (DraftOccurrenceOp (DraftOccurrenceRequest (T.pack recurring) on amounts)))
            _ -> Nothing
    _ -> Nothing


-- | @owl reversal draft|withdraw …@（FR-MGT-004）。下書きまでを作り、確定は @owl post@ で行う。
reversalOperation :: [String] -> Maybe (FilePath, Operation)
reversalOperation = \case
    "draft" : args -> do
        (book, a) <- parsed ["--due"] [] [] args
        fmap (book,) $ case (flag "--due" a, positional a) of
            (True, []) -> Just (OnRecurring DraftDueReversalsOp)
            (False, [entry]) -> Just (OnRecurring (DraftReversalOp (DraftReversalRequest (T.pack entry))))
            _ -> Nothing
    "withdraw" : args -> do
        (book, a) <- parsed [] [] ["--reason"] args
        [entry] <- Just (positional a)
        (book,) . OnRecurring . WithdrawReversalOp . WithdrawReversalRequest (T.pack entry)
            <$> required "--reason" a
    _ -> Nothing
