-- | 返済予定の選択肢の読み取り（設計書 11.2）。
module Interface.Cli.Loan.Parser
    ( purposes
    , basisOf
    , optionalNumber
    , countingOptions
    , dueOptions
    , given
    , choice
    , dueDateRule
    , counting
    , repaymentOf
    )
where

import Control.Monad (guard)
import Data.Maybe (isJust)
import Text.Read (readMaybe)

import Application.Port.Contract.SettlementInput (BasisChoice (..))
import Application.Port.Contract.TermsInput
import Domain.Contract.Purpose (SettlementPurpose (..))
import Domain.Contract.Schedule
import Domain.Shared.Money (RoundingMethod (..))
import Interface.Cli.Args


purposes :: [(String, SettlementPurpose)]
purposes = [("--fees", Fees), ("--interest", Interest), ("--principal", Principal)]


-- | 契約の定めか、支払いのときの合意。どちらか一つ。
basisOf :: Args -> Maybe BasisChoice
basisOf a = case (flag "--as-contracted" a, required "--agreed" a) of
    (True, Nothing) -> Just ContractTerms
    (False, Just agreed) -> Just (Agreement agreed)
    _ -> Nothing


optionalNumber :: Read n => (n -> b) -> String -> Args -> Maybe (Maybe b)
optionalNumber wrap name a = traverse (fmap wrap . readMaybe) (lookup name (valued a))


dueOptions, countingOptions :: [String]
dueOptions = ["--first", "--due", "--every", "--times", "--holiday"]
countingOptions = ["--day-count", "--count-ends", "--count-to", "--round"]


given :: String -> Args -> Bool
given name a = isJust (lookup name (valued a))


choice :: String -> [(String, b)] -> Args -> Maybe b
choice name words' a = lookup name (valued a) >>= (`lookup` words')


dueDateRule :: Args -> Maybe DueDateRule
dueDateRule a =
    DueDateRule
        <$> day "--first" a
        <*> choice "--due" [("same-day", SameDayOfMonth), ("month-end", EndOfMonth)] a
        <*> number "--every" a
        <*> number "--times" a
        <*> choice
            "--holiday"
            [ ("keep", KeepDueDate)
            , ("previous", PreviousBusinessDay)
            , ("next", NextBusinessDay)
            , ("next-in-month", NextBusinessDayInMonth)
            ]
            a


-- | 利息の数え方と端数処理。両端の数え方と休日で動いた期日の扱いは、日割だけが持つ。
counting :: Args -> Maybe (DayCount, RoundingMethod)
counting a = do
    count <-
        lookup "--day-count" (valued a) >>= \case
            "365" -> daily Over365
            "actual" -> daily OverActualYear
            "monthly-365" -> monthly Over365
            "monthly-actual" -> monthly OverActualYear
            _ -> Nothing
    roundingMethod <-
        choice "--round" [("down", Down), ("up", Up), ("half-up", HalfUp), ("half-even", HalfEven)] a
    pure (count, roundingMethod)
    where
        daily basis =
            Daily basis
                <$> choice
                    "--count-ends"
                    [ ("first", ExcludeLastDay)
                    , ("last", ExcludeFirstDay)
                    , ("both", IncludeBothDays)
                    , ("neither", ExcludeBothDays)
                    ]
                    a
                <*> choice "--count-to" [("original", CountToOriginalDate), ("moved", CountToMovedDate)] a
        monthly basis = Monthly basis <$ guard (not (given "--count-ends" a || given "--count-to" a))


repaymentOf :: String -> Maybe RepaymentInput
repaymentOf word = case break (== ':') word of
    ("level", ':' : amount) -> LevelPaymentOf <$> readMaybe amount
    ("principal", ':' : amount) -> LevelPrincipalOf <$> readMaybe amount
    ("maturity", "") -> Just PrincipalAtMaturity
    _ -> Nothing
