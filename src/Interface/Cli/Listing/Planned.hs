-- | 定期取引・期首の取崩し・返済予定・期間配分の照会の構文（設計書 11.2）。
module Interface.Cli.Listing.Planned
    ( planned
    , forecast
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (isPrefixOf)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Interface.Cli.Args
import Interface.Cli.Listing.Type
import Query.ManagementView (ForecastSetting (..), defaultForecastSetting, isUsableSetting)


-- | 定期取引・期首の取崩し・返済予定・期間配分の照会。ほかの語なら、記録する操作として読む。
planned :: [String] -> Maybe (Maybe (FilePath, Listing))
planned = \case
    "recurring" : "show" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of"] rest
        [target] <- Just (positional a)
        (book,) . RecurringOf (T.pack target) <$> optionalDay "--as-of" a
    "recurring" : "list" : rest -> Just (datedList RecurringList rest)
    "recurring" : rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (datedList RecurringList rest)
    "reversal" : "list" : rest -> Just (datedList ReversalList rest)
    "reversal" : rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (datedList ReversalList rest)
    "schedule" : "show" : rest -> Just do
        (book, a) <- parsed ["--all", "--compare"] [] ["--as-of", "--csv", "--payment"] rest
        [target] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        detail <- case (flags a, lookup "--payment" (valued a), lookup "--csv" (valued a)) of
            ([], Nothing, Nothing) -> Just ComingPayments
            (["--all"], Nothing, Nothing) -> Just WholeSchedule
            (["--compare"], Nothing, Nothing) -> Just ComparedSchedule
            ([], Just one, Nothing) ->
                OnePayment <$> ((Left <$> readMaybe one) <|> (Right <$> optionalDay "--payment" a >>= traverse id))
            ([], Nothing, Just file) -> Just (ScheduleFile file)
            _ -> Nothing
        pure (book, LoanSchedule (T.pack target) asOf detail)
    "schedule" : "apportionments" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of", "--counterparty"] rest
        guard (null (positional a))
        asOf <- optionalDay "--as-of" a
        pure (book, Apportionments asOf (text "--counterparty" a))
    "schedule" : "apportionment" : rest -> Just do
        (book, a) <- parsed [] [] ["--number", "--as-of", "--csv"] rest
        [target] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        wanted <- traverse readMaybe (lookup "--number" (valued a))
        pure (book, ApportionmentOf (T.pack target) wanted asOf (lookup "--csv" (valued a)))
    "schedule" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of", "--counterparty"] rest
        guard (null (positional a))
        asOf <- optionalDay "--as-of" a
        pure (book, LoanSchedules asOf (text "--counterparty" a))
    _ -> Nothing
    where
        datedList wanted rest = do
            (book, a) <- parsed [] [] ["--as-of"] rest
            [] <- Just (positional a)
            (book,) . wanted <$> optionalDay "--as-of" a


-- | 資金繰り予測（FR-MGT-007）。見せ方を省けば、残高の予測を示す。
forecast :: [String] -> Maybe (FilePath, Listing)
forecast args = do
    (book, a) <- parsed [] [] ["--as-of", "--horizon", "--trials", "--seed", "--floor"] args
    detail <- case positional a of
        [] -> Just ForecastBalances
        ["run"] -> Just ForecastBalances
        ["validate"] -> Just ForecastValidity
        ["settlement"] -> Just ForecastSettlement
        _ -> Nothing
    asOf <- optionalDay "--as-of" a
    weeks <- orDefault settingWeeks "--horizon" a
    runs <- traverse readMaybe (lookup "--trials" (valued a))
    seed <- orDefault settingSeed "--seed" a
    limit <- orDefault settingFloor "--floor" a
    let
        setting =
            ForecastSetting {settingWeeks = weeks, settingRuns = runs, settingSeed = seed, settingFloor = limit}
    guard (isUsableSetting setting)
    pure (book, CashForecast asOf setting detail)
    where
        orDefault :: Read a => (ForecastSetting -> a) -> String -> Args -> Maybe a
        orDefault usual option a = maybe (Just (usual defaultForecastSetting)) readMaybe (lookup option (valued a))
