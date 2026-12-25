-- | 経済的事実と照合候補の構文。
module Interface.Cli.Operation.Fact
    ( eventOperation
    , matchOperation
    , factContentOf
    , factContentOptions
    , factEditOperation
    )
where

import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Fact.ConfirmFact (ConfirmFactRequest (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactRequest (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactRequest (..))
import Application.Port.Fact.LinkFacts (LinkFactsRequest (..))
import Application.Port.Fact.RetractFact (RetractFactRequest (..))
import Application.Port.Fact.ReviseFact (ReviseFactRequest (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkRequest (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationRequest (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateRequest (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateRequest (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationRequest (..))
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Fact
    ( FactDates (..)
    , FactRelationKind (..)
    , RevisionKind (..)
    )
import Interface.Catalog.Token (factKindTokens)
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | @owl event confirm|discard|retract|link|unlink@（FR-EVT-*）
eventOperation :: [String] -> Maybe (FilePath, Operation)
eventOperation args = do
    (book, a) <- parsed [] [] ["--reason", "--known-on", "--kind", "--amount"] args
    fmap (book,) $ case positional a of
        ["confirm", fact] -> Just (OnFact (ConfirmFactOp (ConfirmFactRequest (T.pack fact))))
        ["discard", fact] -> Just (OnFact (DiscardDraftFactOp (DiscardDraftFactRequest (T.pack fact))))
        ["retract", fact] -> do
            on <- knownOn a
            OnFact . RetractFactOp . RetractFactRequest on (T.pack fact) <$> required "--reason" a
        ["link", from, to] -> do
            kind <-
                lookup "--kind" (valued a)
                    >>= ( `lookup`
                            [ ("settles", Settles)
                            , ("returns", Returns)
                            , ("refunds", Refunds)
                            , ("related", RelatedTo)
                            , ("modifies", Modifies)
                            ]
                        )
            amount <- traverse readMaybe (lookup "--amount" (valued a))
            pure (OnFact (LinkFactsOp (LinkFactsRequest (T.pack from) (T.pack to) kind amount)))
        ["unlink", link] -> reasoned a (\i r -> OnFact (RevokeFactLinkOp (RevokeFactLinkRequest i r))) link
        _ -> Nothing


-- | @owl match confirm OBS EVT | reject OBS EVT | duplicate OBS ORIGINAL | ignore OBS | unresolve OBS@（FR-MAT-*）
matchOperation :: [String] -> Maybe (FilePath, Operation)
matchOperation args = do
    (book, a) <- parsed [] [] ["--reason"] args
    reason <- required "--reason" a
    fmap (book,) $ case positional a of
        ["confirm", observation, fact] ->
            Just
                ( OnIngestion
                    (IdentifyObservationOp (IdentifyObservationRequest (T.pack observation) (T.pack fact) reason))
                )
        ["reject", observation, fact] ->
            Just
                (OnIngestion (RejectCandidateOp (RejectCandidateRequest (T.pack observation) (T.pack fact) reason)))
        ["duplicate", observation, original] ->
            Just
                (OnIngestion (MarkDuplicateOp (MarkDuplicateRequest (T.pack observation) (T.pack original) reason)))
        ["ignore", observation] -> Just (OnIngestion (IgnoreObservationOp (IgnoreObservationRequest (T.pack observation) reason)))
        ["unresolve", observation] ->
            Just
                (OnIngestion (UnresolveObservationOp (UnresolveObservationRequest (T.pack observation) reason)))
        _ -> Nothing


{- | 経済的事実の内容のオプション（@owl event edit|revise@）：
@--kind 種類 --date D --desc T --amount N [--counterparty CP] [--contracted D] [--invoiced D] [--settled D]
[--available D] [--item T]… [--contract CON]@
-}
factContentOf :: Args -> Maybe FactContentRequest
factContentOf a = do
    kind <- text "--kind" a >>= (`lookup` factKindTokens)
    occurred <- day "--date" a
    dates <-
        FactDates occurred
            <$> optionalDay "--contracted" a
            <*> optionalDay "--invoiced" a
            <*> optionalDay "--settled" a
            <*> optionalDay "--available" a
    FactContentRequest kind dates
        <$> required "--desc" a
        <*> pure (text "--counterparty" a)
        <*> number "--amount" a
        <*> pure (many "--item" a)
        <*> pure (text "--contract" a)


factContentOptions :: [String]
factContentOptions =
    [ "--kind"
    , "--date"
    , "--desc"
    , "--counterparty"
    , "--amount"
    , "--contracted"
    , "--invoiced"
    , "--settled"
    , "--available"
    , "--contract"
    ]


{- | @owl event edit <EVT> <内容>@（下書きの事実の編集）と
@owl event revise <EVT> --correct|--add-info <内容> --reason R [--known-on D]@（確定した事実の改訂、FR-EVT-*）
-}
factEditOperation :: [String] -> Maybe (FilePath, Operation)
factEditOperation args = do
    (book, a) <-
        parsed ["--correct", "--add-info"] ["--item"] ("--reason" : "--known-on" : factContentOptions) args
    content <- factContentOf a
    fmap (book,) $ case positional a of
        ["edit", fact] -> Just (OnFact (EditDraftFactOp (EditDraftFactRequest (T.pack fact) content)))
        ["revise", fact] -> do
            kind <- case (flag "--correct" a, flag "--add-info" a) of
                (True, False) -> Just CorrectsRecord
                (False, True) -> Just AddsInformation
                _ -> Nothing
            on <- knownOn a
            OnFact . ReviseFactOp . ReviseFactRequest on (T.pack fact) kind content <$> required "--reason" a
        _ -> Nothing
