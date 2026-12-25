{-# LANGUAGE OverloadedRecordDot #-}

-- | 帳簿価額と、償却・処分の仕訳の明細。
module Domain.Asset.Carrying
    ( assetBalances
    , carryingAmount
    , assetLine
    , disposalLines
    )
where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)

import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Book.Account (AccountId, Side (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Money

import Domain.Ledger.Journal qualified as Journal


assetBalances :: AssetValuation -> Journal.LedgerState -> Day -> (Integer, Integer)
assetBalances valuation ledger date =
    foldl'
        sumLine
        (0, 0)
        [ line
        | entry <- Journal.findPostedEntries ledger
        , Journal.accountingDate entry <= date
        , line <- Journal.journalLines entry
        , Journal.lineResource line == Just valuation.valuedResource
        ]
    where
        AssetAccounts asset accumulated _ = valuation.assetAccounts
        sumLine (cost, depreciation) line =
            let
                value = minor (toMoney (Journal.lineAmount line))
                signed = if Journal.lineSide line == Debit then value else negate value
            in
                ( cost + if Journal.lineAccount line == asset then signed else 0
                , depreciation - if Journal.lineAccount line == accumulated then signed else 0
                )


carryingAmount :: AssetValuation -> Journal.LedgerState -> Day -> Money
carryingAmount valuation ledger date =
    let
        (cost, accumulated) = assetBalances valuation ledger date
    in
        functionalMoney (cost - accumulated)


assetLine :: AccountId -> Side -> ResourceId -> Integer -> Either [AssetError] Journal.LineInput
assetLine account side i amount = do
    positive <- first (const [InvalidAssetJournalAmount]) (mkPositive (functionalMoney amount))
    pure
        (Journal.LineInput account Nothing side positive Nothing Nothing Nothing (Just i) emptyLineTags)


disposalLines
    :: ResourceId
    -> AssetAccounts
    -> DisposalAccounts
    -> Integer
    -> Integer
    -> Integer
    -> Either [AssetError] (NonEmpty Journal.LineInput)
disposalLines i (AssetAccounts asset accumulated _) (DisposalAccounts cash gain loss) proceeds cost depreciation = do
    remove <- assetLine asset Credit i cost
    let
        net = proceeds - (cost - depreciation)
    other <-
        traverse
            (\(account, side, value) -> assetLine account side i value)
            [ (account, side, amount)
            | (account, side, amount) <-
                [ (accumulated, Debit, depreciation)
                , (cash, Debit, proceeds)
                , (gain, Credit, net)
                , (loss, Debit, negate net)
                ]
            , amount > 0
            ]
    pure (remove :| other)
