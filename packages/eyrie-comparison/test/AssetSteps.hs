-- | 固定資産の記録の、並べ方を変えて試す記録（FR-EYR-118）。
module AssetSteps
    ( assetBook
    , assetCommands
    , hasDepreciation
    , hasRevision
    , hasDisposal
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (Day, fromGregorian)
import Domain.Asset
    ( AssetAccounts (..)
    , AssetCommand (..)
    , DisposalAccounts (..)
    , EstimateInput (..)
    , ResourceInput (..)
    )
import Domain.Asset.State (AssetEvent (..))
import Domain.Book
import Domain.Book.Account (AccountCommand (..), NewAccount (..))
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (LineInput (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Eyrie (CommitId)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy

import LedgerSteps
import Steps


-- | 取得と評価が済み、まだ償却していない資産がある帳簿。二つ目の資産は、登録だけが済んでいる。
assetBook :: Either String (Judged CommitId)
assetBook = do
    base <- ledgerBook
    reason <- first show (mkReason "理由一")
    amount <- maybe (Left "amount") Right (positive 600)
    let
        run judged command = do
            events <- first show (decide command (judgedBook judged))
            pure judged {judgedBook = foldl' applyEvent (judgedBook judged) events}
        fact n kind =
            WriteFact
                ( Fact.RecordFact
                    (Fact.KnowledgeInput bought Nothing)
                    (i' n)
                    Fact.AsConfirmed
                    (Fact.Manual reason)
                    ( Fact.FactContent
                        kind
                        (Fact.FactDates bought Nothing Nothing Nothing Nothing)
                        "資産"
                        Nothing
                        (Money JPY 600)
                        []
                        Nothing
                    )
                )
        line account side resource =
            LineInput account Nothing side amount Nothing Nothing Nothing resource emptyLineTags
        recognition =
            Decision.DecisionInput
                (RefResource (i' 60) :| [])
                Decision.Recognition
                Policy.CapitalizePPE
                ( Decision.Postings
                    (line (i' 11) Account.Debit (Just (i' 60)) :| [line (i' 9) Account.Credit Nothing])
                    Nothing
                )
                (Just reason)
                []
                []
                Nothing
                (declaredUser "試験")
                bought
                bought
                False
                Nothing
                []
                Nothing
    foldM
        run
        base
        ( map
            WriteAccount
            [ AddAccount (i' 11) (NewAccount "1902" "機械" (Just (i' 3)) Nothing True False False False)
            , AddAccount (i' 12) (NewAccount "1903" "累計額" (Just (i' 3)) Nothing True True False False)
            ]
            <> [ AdoptPolicy
                    ( Policy.AdoptPolicyVersion
                        Policy.defaultPolicyId
                        Policy.defaultPolicyContent
                        (fromGregorian 2026 11 1)
                        reason
                    )
               ]
            <> [fact 40 Fact.ResourceDisposal, fact 41 Fact.ResourceDisposal]
            <> [ WriteAsset (RegisterResource (i' 60) (ResourceInput "機械" bought (Just bought) Nothing []))
               , WriteAsset (RegisterResource (i' 61) (ResourceInput "器具" bought Nothing Nothing []))
               , WriteDecision
                    ( Decision.RecordDecision
                        (i' 62)
                        recognition
                        (Just (Decision.JournalTarget (i' 63) Journal.Regular "取得" True Nothing [] Nothing))
                    )
               , WriteAsset
                    ( EstablishValuation
                        (i' 60)
                        (i' 62)
                        (i' 64)
                        (AssetAccounts (i' 11) (i' 12) (i' 7))
                        (Money JPY 600)
                        (EstimateInput 6 (Money JPY 0))
                        reason
                    )
               ]
        )


bought :: Day
bought = fromGregorian 2026 11 5


-- | 同じ資産・同じ月に当たりやすいよう、選択肢を少なくする。
assetCommands :: CommitId -> BookState -> Gen [BookCommand]
assetCommands name state =
    frequency
        [
            ( 7
            , do
                (period, date) <-
                    elements
                        [ (PeriodId "2026-11", fromGregorian 2026 11 30)
                        , (PeriodId "2026-12", fromGregorian 2026 12 31)
                        ]
                asset
                    (RunDepreciation period date (Map.singleton (i' 60) (fresh name, numbered 1 name)) <$> arbitrary)
            )
        ,
            ( 7
            , asset
                ( ReviseEstimate (i' 60) (fresh name)
                    <$> elements [fromGregorian 2026 12 1, fromGregorian 2026 12 20]
                    <*> (EstimateInput <$> elements [6, 12] <*> pure (Money JPY 0))
                    <*> why
                )
            )
        ,
            ( 9
            , asset
                ( DisposeAsset (i' 60)
                    <$> elements [i' 40, i' 41]
                    <*> pure (fresh name)
                    <*> pure (numbered 1 name)
                    <*> elements [fromGregorian 2026 11 30, fromGregorian 2026 12 31]
                    <*> elements [Money JPY 0, Money JPY 400, Money JPY 900]
                    <*> pure (DisposalAccounts (i' 5) (i' 7) (i' 7))
                    <*> why
                    <*> arbitrary
                )
            )
        ,
            ( 2
            , asset (MarkAvailable (i' 61) <$> elements [bought, fromGregorian 2026 11 6] <*> why)
            )
        , (3, one' WriteJournal ((`Journal.Post` []) <$> entryIn))
        ,
            ( 4
            , one'
                WriteJournal
                ((\i -> Journal.Reverse i (fresh name) (fromGregorian 2026 12 31)) <$> entryIn <*> why)
            )
        , (1, one' WriteJournal (Journal.DiscardDraft <$> entryIn))
        ,
            ( 1
            , one'
                WriteFact
                (Fact.RetractFact (Fact.KnowledgeInput bought Nothing) <$> elements [i' 40, i' 41] <*> why)
            )
        ,
            ( 1
            , one'
                WriteAccount
                (elements [DeactivateAccount, ReactivateAccount] <*> elements [i' 11, i' 12] <*> why)
            )
        ,
            ( 1
            , one'
                AdoptPolicy
                ( Policy.AdoptPolicyVersion
                    Policy.defaultPolicyId
                    Policy.defaultPolicyContent
                    (fromGregorian 2026 12 1)
                    <$> why
                )
            )
        ]
    where
        one' wrap = fmap (pure . wrap)
        asset = one' WriteAsset
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        entryIn = elements (fresh name : Journal.findAllEntryIds (bookLedger state))


hasDepreciation, hasRevision, hasDisposal :: Map CommitId Written -> Bool
hasDepreciation = wroteAny \case
    DecisionEvent (Decision.DecisionProposed d) ->
        Decision.inputKind (Decision.decisionInput d) == Decision.Measurement
    _ -> False
hasRevision = wroteAny \case AssetEvent (AssetEstimateRevised _ _) -> True; _ -> False
hasDisposal = wroteAny \case AssetEvent (AssetDisposed _ _) -> True; _ -> False
