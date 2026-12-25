-- | 証憑の構文。
module Interface.Cli.Operation.Evidence
    ( evidenceOperations
    , evidenceOperation
    , documentFieldsOperation
    )
where

import Control.Monad (guard)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Evidence.ChangeEvidenceCounterparty (ChangeEvidenceCounterpartyRequest (..))
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverRequest (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceRequest (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceRequest (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceRequest (..), WaiverInput (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Domain.Evidence (WaiverKind (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | 証憑の記録の操作の名前（原本の取込・検索・取得は別の構文）。
evidenceOperations :: [String]
evidenceOperations = ["link", "unlink", "supersede", "withdraw", "waive", "revoke-waiver", "counterparty"]


-- | @owl evidence link|unlink|supersede|withdraw|waive|revoke-waiver|counterparty@（FR-EVD-*）
evidenceOperation :: [String] -> Maybe (FilePath, Operation)
evidenceOperation args = do
    (book, a) <-
        parsed
            ["--not-required", "--unobtainable", "--not-yet", "--lost"]
            []
            ["--reason", "--note", "--counterparty", "--legal-exception"]
            args
    fmap (book,) $ case positional a of
        ["link", evidence, subject] ->
            Just
                ( OnEvidence
                    (LinkEvidenceOp (LinkEvidenceRequest (T.pack subject) (T.pack evidence) (text "--note" a)))
                )
        ["unlink", link] -> reasoned a (\i r -> OnEvidence (UnlinkEvidenceOp (UnlinkEvidenceRequest i r))) link
        ["supersede", old, new] ->
            OnEvidence . SupersedeEvidenceOp . SupersedeEvidenceRequest (T.pack old) (T.pack new)
                <$> required "--reason" a
        ["withdraw", evidence] -> reasoned a (\i r -> OnEvidence (WithdrawEvidenceOp (WithdrawEvidenceRequest i r))) evidence
        ["waive", subject] -> do
            kind <- case ([k | (f, k) <- waivers, flag f a], text "--legal-exception" a) of
                ([k], Nothing) -> Just (Plain k)
                ([], Just rule) -> Just (ByLegalException rule)
                _ -> Nothing
            OnEvidence . WaiveEvidenceOp . WaiveEvidenceRequest (T.pack subject) kind <$> required "--reason" a
        ["revoke-waiver", waiver] -> reasoned a (\i r -> OnEvidence (RevokeWaiverOp (RevokeWaiverRequest i r))) waiver
        ["counterparty", evidence] ->
            OnEvidence
                . ChangeEvidenceCounterpartyOp
                . ChangeEvidenceCounterpartyRequest (T.pack evidence) (text "--counterparty" a)
                <$> required "--reason" a
        _ -> Nothing
    where
        waivers =
            [ ("--not-required", NotRequired)
            , ("--unobtainable", Unobtainable)
            , ("--not-yet", NotYetObtained)
            , ("--lost", Lost)
            ]


{- | @owl evidence confirm-fields <EVD> [--date D] [--issued D] [--amount N] [--counterparty T] [--issuer T]
[--recipient T] [--registration T] [--content T] [--tax 税率%:対価:税額]…@（証憑の記載事項の確認、FR-EVD-*）
-}
documentFieldsOperation :: [String] -> Maybe (FilePath, Operation)
documentFieldsOperation args = do
    (book, a) <-
        parsed
            []
            ["--tax"]
            [ "--date"
            , "--issued"
            , "--amount"
            , "--counterparty"
            , "--issuer"
            , "--recipient"
            , "--registration"
            , "--content"
            ]
            args
    evidence <- case positional a of
        ["confirm-fields", e] -> Just (T.pack e)
        _ -> Nothing
    breakdown <- traverse taxOf (many "--tax" a)
    request <-
        ConfirmDocumentFieldsRequest evidence
            <$> optionalDay "--date" a
            <*> optionalDay "--issued" a
            <*> traverse readMaybe (lookup "--amount" (valued a))
            <*> pure (text "--counterparty" a)
            <*> pure (text "--issuer" a)
            <*> pure (text "--recipient" a)
            <*> pure (text "--registration" a)
            <*> pure (text "--content" a)
            <*> pure (breakdown <$ guard (not (null breakdown)))
    pure (book, OnEvidence (ConfirmDocumentFieldsOp request))
    where
        taxOf t = case T.splitOn ":" t of
            [rate, base, tax] ->
                (,,)
                    <$> ((/ 100) . toRational <$> (readMaybe (T.unpack rate) :: Maybe Integer))
                    <*> readMaybe (T.unpack base)
                    <*> readMaybe (T.unpack tax)
            _ -> Nothing
