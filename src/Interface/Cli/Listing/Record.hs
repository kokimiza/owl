-- | 記録・マスタ・科目・照合候補の照会の構文（設計書 11.2）。
module Interface.Cli.Listing.Record
    ( recordOptions
    , recordQuery
    , recordList
    , find
    , accounts
    , accountRows
    , masters
    , matches
    )
where

import Control.Monad (guard)
import Data.Maybe (isNothing)

import Data.Text qualified as T

import Domain.Book.Account (AccountType (..))
import Interface.Cli.Args
import Interface.Cli.Listing.Syntax
import Interface.Cli.Listing.Type
import Query.Traceability (NodeKind (..))


-- | 条件のオプション。金額は円。日付は @--date@ か @--from@・@--to@ のどちらか。
recordOptions :: [String]
recordOptions = ["--date", "--from", "--to", "--amount", "--account", "--counterparty", "--text"]


recordQuery :: [NodeKind] -> Args -> Maybe RecordQuery
recordQuery kinds a = do
    exact <- optionalDay "--date" a
    from <- optionalDay "--from" a
    to <- optionalDay "--to" a
    guard (isNothing exact || isNothing from && isNothing to)
    guard (ordered from to)
    amount <- optionalNumber "--amount" a
    pure
        ( RecordQuery
            kinds
            (maybe from Just exact)
            (maybe to Just exact)
            amount
            (text "--account" a)
            (text "--counterparty" a)
            (text "--text" a)
        )


recordList :: NodeKind -> [String] -> Maybe (FilePath, Listing)
recordList kind args = do
    (book, a) <- parsed [] [] recordOptions args
    guard (null (positional a))
    query <- recordQuery [kind] a
    pure (book, Records query)


-- | @owl find@。条件がなければ帳簿のすべてを並べてしまうので、一つ以上を求める。
find :: [String] -> Maybe (FilePath, Listing)
find args = do
    (book, a) <- parsed [] ["--kind"] recordOptions args
    guard (null (positional a))
    kinds <- traverse (`lookup` kindWords) (many "--kind" a)
    query <- recordQuery kinds a
    guard (query /= RecordQuery [] Nothing Nothing Nothing Nothing Nothing Nothing)
    pure (book, Records query)
    where
        kindWords =
            [ ("evidence", EvidenceNode)
            , ("observation", ObservationNode)
            , ("event", FactNode)
            , ("policy", PolicyNode)
            , ("assessment", AssessmentNode)
            , ("decision", DecisionNode)
            , ("journal", JournalNode)
            , ("clearing", ClearingNode)
            , ("reconciliation", ReconciliationNode)
            , ("asset", ResourceNode)
            , ("import", ImportNode)
            , ("account", AccountNode)
            , ("subaccount", SubaccountNode)
            , ("close", CloseNode)
            , ("report", ReportNode)
            , ("office", OfficeNode)
            , ("counterparty", CounterpartyNode)
            , ("template", TemplateNode)
            ]


accounts :: [String] -> Maybe (Maybe (FilePath, Listing))
accounts = \case
    "list" : rest -> Just (accountRows rest)
    "tree" : rest -> Just (accountRows rest)
    "show" : rest -> Just (single (OneRecord [AccountNode]) rest)
    "balance" : rest -> Just do
        (book, a) <- parsed ["--all-subaccounts"] [] ["--as-of", "--subaccount"] rest
        [account] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        scope <- case (flag "--all-subaccounts" a, text "--subaccount" a) of
            (True, Nothing) -> Just EachSubaccount
            (False, Just sub) -> Just (OneSubaccount sub)
            (False, Nothing) -> Just WholeAccount
            (True, Just _) -> Nothing
        pure (book, AccountBalance (T.pack account) asOf scope)
    "subaccount" : "list" : rest -> Just (single Subaccounts rest)
    "subaccount" : "show" : rest -> Just (single (OneRecord [SubaccountNode]) rest)
    _ -> Nothing


accountRows :: [String] -> Maybe (FilePath, Listing)
accountRows args = do
    (book, a) <- parsed [] [] ["--element"] args
    guard (null (positional a))
    element <- traverse (`lookup` elements) (lookup "--element" (valued a))
    pure (book, AccountRows element)
    where
        elements =
            [ ("asset", Asset)
            , ("liability", Liability)
            , ("equity", Equity)
            , ("income", Income)
            , ("expense", Expense)
            ]


masters :: [String] -> Maybe (FilePath, Listing)
masters = \case
    "accounts" : rest -> accountRows rest
    table : rest
        | Just wanted <- lookup table tables -> bare (MasterRows wanted) rest
    _ -> Nothing
    where
        tables = [("office", OfficeTable), ("counterparty", CounterpartyTable), ("template", TemplateTable)]


-- | 引数なしは未解決の一覧、観測の識別子だけならその候補。ほかは記録する操作として読む。
matches :: [String] -> Maybe (Maybe (FilePath, Listing))
matches args = case parsed [] [] [] args of
    Just (book, a)
        | [] <- positional a -> Just (Just (book, UnresolvedObservations))
        | [target] <- positional a
        , "OBS-" `T.isPrefixOf` T.pack target ->
            Just (Just (book, MatchesFor (T.pack target)))
    _ -> Nothing
