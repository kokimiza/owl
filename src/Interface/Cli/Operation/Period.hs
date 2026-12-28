-- | 締め・期間・帳簿の設定・方針の構文。
module Interface.Cli.Operation.Period
    ( closeOperation
    , periodOperation
    , policyOperation
    , bookSettingOperation
    )
where

import Control.Monad (guard)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Book.ChangeBookSetting
    ( BookSettingRequest (..)
    , ChangeBookSettingRequest (..)
    )
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Closing.CloseYear (CloseYearRequest (..))
import Application.Port.Closing.ReopenClose (ReopenCloseRequest (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionRequest (..))
import Domain.Book (emptyCheckInputs)
import Domain.Policy (PolicyTransition (..))
import Domain.Shared.Money (RoundingMethod (..))
import Interface.Catalog.Token (entityKindTokens)
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | @owl close <YYYY-MM> | --year <FY>@ @[--ack CHK=理由 …]@
closeOperation :: [String] -> Maybe (FilePath, Operation)
closeOperation args = do
    (book, a) <- parsed [] ["--ack"] ["--year"] args
    acks <- acknowledgements a
    case (positional a, text "--year" a) of
        ([period], Nothing) -> pure (book, OnPeriod (ClosePeriodOp (ClosePeriodRequest (T.pack period) acks emptyCheckInputs)))
        ([], Just year) -> pure (book, OnPeriod (CloseYearOp (CloseYearRequest year acks emptyCheckInputs)))
        _ -> Nothing


-- | @owl period add-year --from <日> --to <日>@ / @reopen <締め> --reason [--already-filed]@
periodOperation :: [String] -> Maybe (FilePath, Operation)
periodOperation args = do
    (book, a) <- parsed ["--already-filed"] [] ["--from", "--to", "--reason"] args
    fmap (book,) $ case positional a of
        ["add-year"] -> OnPeriod . AddFiscalYearOp <$> (AddFiscalYearRequest <$> day "--from" a <*> day "--to" a)
        ["reopen", close] ->
            OnPeriod
                . ReopenCloseOp
                . (\reason -> ReopenCloseRequest (T.pack close) reason (flag "--already-filed" a))
                <$> required "--reason" a
        _ -> Nothing


-- | @owl policy adopt --from D [--retrospective] [--rounding down|up|half-up|half-even] [--threshold JPY] --reason R@（FR-POL-*）
policyOperation :: [String] -> Maybe (FilePath, Operation)
policyOperation args = do
    (book, a) <- parsed ["--retrospective"] [] ["--from", "--rounding", "--threshold", "--reason"] args
    guard (positional a == ["adopt"])
    rounding <-
        traverse
            (`lookup` [("down", Down), ("up", Up), ("half-up", HalfUp), ("half-even", HalfEven)])
            (lookup "--rounding" (valued a))
    threshold <- traverse readMaybe (lookup "--threshold" (valued a))
    request <-
        AdoptPolicyVersionRequest (if flag "--retrospective" a then Retrospective else Prospective)
            <$> day "--from" a
            <*> pure rounding
            <*> pure threshold
            <*> required "--reason" a
    pure (book, OnPeriod (AdoptPolicyVersionOp request))


-- | @owl book rename NAME | entity NAME --kind 個人事業主|法人|個人 | currency CODE | time-zone ZONE --reason R@（B3）
bookSettingOperation :: [String] -> Maybe (FilePath, Operation)
bookSettingOperation args = do
    (book, a) <- parsed [] [] ["--kind", "--reason"] args
    setting <- case positional a of
        ["rename", name] -> Just (RenameBookTo (T.pack name))
        ["entity", name] -> ChangeEntityTo (T.pack name) <$> (text "--kind" a >>= (`lookup` entityKindTokens))
        ["currency", code'] -> Just (ChangeCurrencyTo (T.pack code'))
        ["time-zone", zone] -> Just (ChangeTimeZoneTo (T.pack zone))
        _ -> Nothing
    (book,) . OnPeriod . ChangeBookSettingOp . ChangeBookSettingRequest setting
        <$> required "--reason" a
