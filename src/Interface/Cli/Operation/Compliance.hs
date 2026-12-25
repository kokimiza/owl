-- | 法定保存の構文。
module Interface.Cli.Operation.Compliance
    ( complianceOperation
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeRequest (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationRequest (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceRequest (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionRequest (..))
import Application.Port.Compliance.RecordPreservation
    ( RecordPreservationRequest (..)
    , TamperRequest (..)
    )
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationRequest (..))
import Domain.Preservation
    ( DocumentCategory (..)
    , ObligationInput (..)
    , PreservationProfile (..)
    , SearchArrangement (..)
    , TamperMeasure (..)
    )
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


{- | 法定保存の記録（@owl compliance classify|oblige|recalculate|release|measure|practice|reassess@）。
@reassess@ は証憑を省略すれば、適合と判定できていない電子取引データのすべてを評価し直す。
-}
complianceOperation :: [String] -> Maybe (FilePath, Operation)
complianceOperation args = do
    (book, a) <-
        parsed
            []
            ["--answer"]
            [ "--evidence"
            , "--as"
            , "--reason"
            , "--period"
            , "--category"
            , "--base-day"
            , "--deduction"
            , "--loss-year"
            , "--measure"
            , "--regulation"
            , "--obligation"
            , "--detail"
            , "--search"
            ]
            args
    let
        choice :: String -> [(String, x)] -> Maybe x
        choice name table = lookup name (valued a) >>= (`lookup` table)
        answered name = case lookup name (valued a) of
            Nothing -> Just Nothing
            Just v -> Just <$> lookup v [("yes", True), ("no", False)]
        -- 表にない値は @other:説明@ だけを受ける
        described :: (Text -> x) -> String -> [(String, x)] -> Maybe x
        described other name table =
            choice name table <|> do
                t <- required name a >>= fmap T.strip . T.stripPrefix "other:"
                other t <$ guard (not (T.null t))
    fmap (book,) $ case positional a of
        ["reassess"] -> do
            only ["--evidence"] a
            pure (OnCompliance (ReassessComplianceOp (ReassessComplianceRequest (text "--evidence" a))))
        ["classify", evidence] -> do
            only ["--as", "--reason"] a
            profile <-
                choice
                    "--as"
                    [ ("electronic", ElectronicTransactionPreservation)
                    , ("scanner", ScannerPreservation)
                    , ("book", ElectronicBookPreservation)
                    , ("document", TaxDocumentPreservation)
                    , ("reference", NonStatutoryReference)
                    ]
            OnCompliance . ClassifyEvidenceOp . ClassifyEvidenceRequest (T.pack evidence) profile
                <$> required "--reason" a
        ["oblige", evidence] -> do
            only ["--period", "--category", "--base-day", "--deduction", "--loss-year"] a
            period <- required "--period" a
            category <-
                choice
                    "--category"
                    [ ("statutory-books", StatutoryBooks)
                    , ("other-books", OtherBooks)
                    , ("financial-statements", FinancialStatements)
                    , ("cash-documents", CashTransactionDocuments)
                    , ("other-documents", OtherDocuments)
                    , ("related-party", RelatedPartySpecifiedMatters)
                    ]
            OnCompliance . EstablishObligationOp . EstablishObligationRequest (T.pack evidence) period
                <$> ( ObligationInput category
                        <$> optionalDay "--base-day" a
                        <*> answered "--deduction"
                        <*> answered "--loss-year"
                    )
        ["recalculate", obligation] -> do
            only ["--reason"] a
            OnCompliance . RecalculateRetentionOp . RecalculateRetentionRequest (T.pack obligation)
                <$> required "--reason" a
        ["release", obligation] -> do
            only ["--reason"] a
            OnCompliance . ReleaseObligationOp . ReleaseObligationRequest (T.pack obligation)
                <$> required "--reason" a
        ["measure", evidence] -> do
            only ["--measure", "--regulation", "--obligation", "--detail"] a
            measure <- case (lookup "--measure" (valued a), text "--regulation" a) of
                (Just "regulation", Just regulation) -> Just (ByRegulation regulation)
                (Just _, Nothing) ->
                    Applied
                        <$> described
                            OtherMeasure
                            "--measure"
                            [ ("timestamp-received", TimestampReceived)
                            , ("timestamp-applied", TimestampApplied)
                            , ("correction-history", CorrectionHistorySystem)
                            , ("specified-system", SpecifiedRecordSystem)
                            ]
                _ -> Nothing
            OnCompliance
                . RecordPreservationOp
                . RecordPreservationRequest (T.pack evidence) (text "--obligation" a) measure
                <$> required "--detail" a
        ["practice", period] -> do
            only ["--search", "--answer"] a
            arrangement <-
                described
                    OtherException
                    "--search"
                    [ ("function", SearchFunction)
                    , ("sales-threshold", SalesThresholdExemption)
                    , ("paper-output", OrganizedPaperOutput)
                    , ("grace", GraceMeasure)
                    ]
            OnCompliance . DeclarePracticeOp . DeclarePracticeRequest (T.pack period) arrangement
                <$> traverse conditionAnswer (many "--answer" a)
        _ -> Nothing
