-- | 競合の確認のための、系列ごとの試算表の差（FR-DST-008）。
module Domain.Book.Merge.TrialBalance
    ( TrialBalanceDifference (..)
    , trialBalanceDifferences
    )
where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (AccountId, code, findAccount, name)
import Domain.Book.State (BookState, bookChart, bookLedger)
import Domain.Ledger.Journal (findPostedEntries, journalLines, lineAccount, signedAmount)
import Domain.Shared.Id (Id (..), Kind (KTx))


-- | 系列ごとに残高が違う科目（試算表の差、FR-DST-008）。残高は借方を正とする。
data TrialBalanceDifference = TrialBalanceDifference {
    diffAccount :: AccountId
    , diffAccountCode :: Text
    , diffAccountName :: Text
    , diffBalances :: [(Id 'KTx, Integer)]
    -- ^ 系列の末端ごとの残高（その系列に科目や転記がなければ零）。
    }
    deriving stock (Eq, Show)


-- | 系列ごとの試算表（転記済み仕訳の科目別残高）を比べ、残高が違う科目だけを出す。
trialBalanceDifferences :: [(Id 'KTx, BookState)] -> [TrialBalanceDifference]
trialBalanceDifferences branches =
    [ TrialBalanceDifference account (foldMap' code (UUID.toText u)) (foldMap' name "") amounts
    | account@(Id u) <- Set.toAscList (foldMap (Map.keysSet . snd) balances)
    , let
        amounts = [(tip, Map.findWithDefault 0 account of') | (tip, of') <- balances]
        found = foldr (\(_, state) other -> findAccount account (bookChart state) <|> other) Nothing branches
        foldMap' part missing = maybe missing part found
    , Set.size (Set.fromList (map snd amounts)) > 1
    ]
    where
        balances = fmap balancesOf <$> branches


balancesOf :: BookState -> Map AccountId Integer
balancesOf state =
    Map.fromListWith
        (+)
        [ (lineAccount line, signedAmount line)
        | entry <- findPostedEntries (bookLedger state)
        , line <- journalLines entry
        ]
