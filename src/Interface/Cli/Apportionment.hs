{- | 前払・前受の期間配分のコマンドの構文（設計書 6.34.4、FR-SCH-008）：
@owl contract apportion|end-apportionment|retract-apportionment@。

配分の方法・端数処理・前払か前受かには既定値がない。足りなければ受け付けない。
-}
module Interface.Cli.Apportionment
    ( ApportionmentAction (..)
    , apportionmentCommand
    )
where

import Data.List (partition)

import Data.Text qualified as T

import Application.Port.Contract.ApportionAmount (ApportionAmountRequest (..))
import Application.Port.Contract.EndApportionment (EndApportionmentRequest (..))
import Application.Port.Contract.RetractApportionment (RetractApportionmentRequest (..))
import Domain.Contract.Apportionment
import Domain.Shared.Money (RoundingMethod (..))
import Interface.Cli.Args
import Interface.Cli.Loan (Attempt (..))


data ApportionmentAction
    = ApportionAmountAction ApportionAmountRequest
    | EndApportionmentAction EndApportionmentRequest
    | RetractApportionmentAction RetractApportionmentRequest
    deriving stock (Eq, Show)


-- | 契約のサブコマンドのうち、期間配分に関わるもの。ほかのサブコマンドなら外側が 'Nothing'。
apportionmentCommand :: [String] -> Maybe (Maybe (FilePath, (Attempt, ApportionmentAction)))
apportionmentCommand = \case
    "apportion" : rest -> Just (attempted apportion rest)
    "end-apportionment" : rest -> Just (attempted end rest)
    "retract-apportionment" : rest -> Just (attempted retract rest)
    _ -> Nothing
    where
        attempted form args = case partition (== "--dry-run") args of
            ([], rest) -> fmap (Record,) <$> form rest
            ([_], rest) -> fmap (DryRun,) <$> form rest
            _ -> Nothing


apportion :: [String] -> Maybe (FilePath, ApportionmentAction)
apportion args = do
    (book, a) <-
        parsed ["--prepaid", "--received"] [] ["--total", "--from", "--to", "--by", "--round"] args
    [contract] <- Just (positional a)
    direction <- case (flag "--prepaid" a, flag "--received" a) of
        (True, False) -> Just PaidInAdvance
        (False, True) -> Just ReceivedInAdvance
        _ -> Nothing
    total <- number "--total" a
    from <- day "--from" a
    to <- day "--to" a
    basis <-
        choice
            "--by"
            [ ("day", ByDay)
            , ("month", ByCalendarMonth)
            , ("month-from-start", ByContractMonth CountFirstMonth)
            , ("month-from-next", ByContractMonth SkipFirstMonth)
            ]
            a
    method <-
        choice "--round" [("down", Down), ("up", Up), ("half-up", HalfUp), ("half-even", HalfEven)] a
    pure
        ( book
        , ApportionAmountAction
            ApportionAmountRequest {
                aaContract = T.pack contract
                , aaSide = direction
                , aaTotal = total
                , aaFrom = from
                , aaTo = to
                , aaBasis = basis
                , aaRounding = method
                }
        )
    where
        choice name words' a = lookup name (valued a) >>= (`lookup` words')


end :: [String] -> Maybe (FilePath, ApportionmentAction)
end args = do
    (book, a) <- parsed [] [] ["--number", "--on", "--refund", "--reason"] args
    [contract] <- Just (positional a)
    request <-
        EndApportionmentRequest (T.pack contract)
            <$> number "--number" a
            <*> day "--on" a
            <*> number "--refund" a
            <*> required "--reason" a
    pure (book, EndApportionmentAction request)


retract :: [String] -> Maybe (FilePath, ApportionmentAction)
retract args = do
    (book, a) <- parsed [] [] ["--number", "--reason"] args
    [contract] <- Just (positional a)
    request <-
        RetractApportionmentRequest (T.pack contract) <$> number "--number" a <*> required "--reason" a
    pure (book, RetractApportionmentAction request)
