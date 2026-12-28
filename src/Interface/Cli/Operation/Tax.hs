-- | 納税者と税務判定の構文。
module Interface.Cli.Operation.Tax
    ( taxpayerOperation
    , taxOperation
    )
where

import Control.Monad (guard)
import Data.Maybe (isJust, isNothing)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Input (ProfileRequest (..))
import Application.Port.Tax.AssessTax (AssessTaxRequest (..), TaxContentRequest (..))
import Application.Port.Tax.ConfirmLineTax (ConfirmLineTaxRequest (..), RegistrationRequest (..))
import Application.Port.Tax.ReassessTax (ReassessTaxRequest (..))
import Application.Port.Tax.RecordTaxReturn (AmendsRequest (..), RecordTaxReturnRequest (..))
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnRequest (..))
import Application.Port.Taxpayer.CorrectPeriodProfile (CorrectPeriodProfileRequest (..))
import Application.Port.Taxpayer.RecordPeriodProfile (RecordPeriodProfileRequest (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerRequest (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod (SelectConsumptionTaxMethodRequest (..))
import Domain.LegalRule (ConsumptionTaxStatus (..), TaxpayerType (..))
import Domain.Tax (TaxCategory (..))
import Domain.Taxpayer (ConsumptionTaxMethod (..), Filing (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word

import Domain.Management.Tags qualified as Line
import Domain.TaxReturn qualified as Filed


{- | @owl taxpayer register --legal-name 名前 [--business-name 屋号]@ /
@profile add|correct <課税期間> …@ / @method select <課税期間> <方式> …@（FR-TXP-001〜003）
-}
taxpayerOperation :: [String] -> Maybe (FilePath, Operation)
taxpayerOperation args = do
    (book, a) <-
        parsed
            []
            ["--answer"]
            [ "--legal-name"
            , "--business-name"
            , "--from"
            , "--to"
            , "--type"
            , "--filing"
            , "--consumption-tax"
            , "--invoice"
            , "--invoice-on"
            , "--fiscal-year"
            , "--rules"
            , "--base-taxable-sales"
            , "--base-sales"
            , "--extension"
            , "--reason"
            , "--applied-on"
            , "--election"
            ]
            args
    let
        profile period = do
            kind <-
                choice
                    "--type"
                    [ ("individual", IndividualBusiness)
                    , ("corporation", Corporation)
                    , ("non-business", NonBusinessIndividual)
                    ]
            filing <-
                choice "--filing" [("blue", BlueReturn), ("white", WhiteReturn), ("none", NoBusinessFiling)]
            tax <-
                choice
                    "--consumption-tax"
                    [("taxable", TaxableBusiness), ("exempt", ExemptBusiness), ("not-in-business", NotInBusiness)]
            invoice <- case (text "--invoice" a, day "--invoice-on" a) of
                (Nothing, Nothing) -> Just Nothing
                (Just registration, Just on) -> Just (Just (registration, on))
                _ -> Nothing
            ProfileRequest (T.pack period)
                <$> day "--from" a
                <*> day "--to" a
                <*> pure kind
                <*> pure filing
                <*> pure tax
                <*> pure invoice
                <*> required "--fiscal-year" a
                <*> required "--rules" a
                <*> optionalNumber "--base-taxable-sales"
                <*> optionalNumber "--base-sales"
                <*> maybe (Just 0) readMaybe (lookup "--extension" (valued a))
        choice :: String -> [(String, x)] -> Maybe x
        choice name table = lookup name (valued a) >>= (`lookup` table)
        optionalNumber name = traverse readMaybe (lookup name (valued a))
    fmap (book,) $ case positional a of
        ["register"] ->
            OnTax . RegisterTaxpayerOp . (`RegisterTaxpayerRequest` text "--business-name" a)
                <$> required "--legal-name" a
        ["profile", "add", period] -> OnTax . RecordPeriodProfileOp . RecordPeriodProfileRequest <$> profile period
        ["profile", "correct", period] ->
            OnTax . CorrectPeriodProfileOp
                <$> (CorrectPeriodProfileRequest <$> profile period <*> required "--reason" a)
        ["method", "select", period, method] -> do
            m <-
                lookup
                    method
                    [ ("general", GeneralTaxation)
                    , ("simplified", SimplifiedTaxation)
                    , ("two-tenths", SpecialTwoTenths)
                    , ("three-tenths", SpecialThreeTenths)
                    ]
            answers <- traverse conditionAnswer (many "--answer" a)
            appliedOn <- optionalDay "--applied-on" a
            pure
                ( OnTax
                    ( SelectConsumptionTaxMethodOp
                        (SelectConsumptionTaxMethodRequest (T.pack period) m answers appliedOn (text "--election" a))
                    )
                )
        _ -> Nothing


{- | @owl tax assess <対象> --period <課税期間> <内容>@ / @reassess <TAX> <内容> --reason@（FR-TAX-001〜004・014）。
内容は @--category --rule [--rate --amount --tax] [--evidence …] [--answer 前提=yes|no …]@。
-}
taxOperation :: [String] -> Maybe (FilePath, Operation)
taxOperation = \case
    "confirm" : args -> confirmOperation args
    "return" : args -> returnOperation args
    args -> judgementOperation args


judgementOperation :: [String] -> Maybe (FilePath, Operation)
judgementOperation args = do
    (book, a) <-
        parsed
            []
            ["--evidence", "--answer"]
            ["--period", "--category", "--rule", "--rate", "--amount", "--tax", "--reason"]
            args
    category <-
        lookup "--category" (valued a)
            >>= ( `lookup`
                    [ ("taxable", Taxable)
                    , ("non-taxable", NonTaxable)
                    , ("not-subject", NotSubjectToTax)
                    , ("export-exempt", ExportExempt)
                    ]
                )
    rule <- required "--rule" a
    rate <- traverse percentage (lookup "--rate" (valued a))
    taxable <- traverse readMaybe (lookup "--amount" (valued a))
    tax <- traverse readMaybe (lookup "--tax" (valued a))
    answers <- traverse conditionAnswer (many "--answer" a)
    let
        content = TaxContentRequest category rule rate taxable tax (many "--evidence" a) answers
    fmap (book,) $ case positional a of
        ["assess", subject]
            | isNothing (text "--reason" a) ->
                (\period -> OnTax (AssessTaxOp (AssessTaxRequest (T.pack subject) period content)))
                    <$> required "--period" a
        ["reassess", previous]
            | isNothing (text "--period" a) ->
                OnTax . ReassessTaxOp . ReassessTaxRequest (T.pack previous) content <$> required "--reason" a
        _ -> Nothing


-- | @owl tax confirm JE/n … --reason@：明細の消費税の、後から確かめた項目（FR-JNL-015）。
confirmOperation :: [String] -> Maybe (FilePath, Operation)
confirmOperation args = do
    (book, a) <-
        parsed
            ["--not-registered"]
            []
            ["--treatment", "--rate", "--price", "--tax", "--registration", "--checked-on", "--reason"]
            args
    [line] <- Just (positional a)
    treatment <- traverse (`lookup` treatmentWords) (text "--treatment" a)
    rate <- traverse percentage (lookup "--rate" (valued a))
    inclusive <- traverse (`lookup` priceWords) (text "--price" a)
    taxAmount <- traverse readMaybe (lookup "--tax" (valued a))
    checkedOn <- optionalDay "--checked-on" a
    registration <- case (text "--registration" a, flag "--not-registered" a, checkedOn) of
        (Nothing, False, Nothing) -> Just Nothing
        (Just written, False, on) -> Just (Just (NumberRequest written on))
        (Nothing, True, Just on) -> Just (Just (NotRegisteredRequest on))
        _ -> Nothing
    guard
        (isJust treatment || isJust rate || isJust inclusive || isJust taxAmount || isJust registration)
    reason <- required "--reason" a
    pure
        ( book
        , OnTax . ConfirmLineTaxOp $
            ConfirmLineTaxRequest (T.pack line) treatment rate inclusive taxAmount registration reason
        )
    where
        treatmentWords =
            [ ("standard-rated", Line.StandardRated)
            , ("reduced-food", Line.ReducedFood)
            , ("reduced-newspaper", Line.ReducedNewspaper)
            , ("non-taxable", Line.NonTaxable)
            , ("not-subject", Line.NotSubjectToTax)
            , ("export-exempt", Line.ExportExempt)
            , ("unconfirmed", Line.TreatmentUnconfirmed)
            ]
        priceWords = [("with-tax", Just True), ("without-tax", Just False), ("unconfirmed", Nothing)]


-- | @owl tax return <課税期間> --of 税目 --on 提出日 … | withdraw RTN --reason@：提出した申告の記録（FR-AMD-004）。
returnOperation :: [String] -> Maybe (FilePath, Operation)
returnOperation args = do
    (book, a) <- parsed ["--by-authority"] [] ["--of", "--on", "--report", "--amends", "--reason"] args
    fmap ((book,) . OnTax) $ case positional a of
        ["withdraw", i] -> do
            guard (null (flags a) && all (isNothing . (`text` a)) ["--of", "--on", "--report", "--amends"])
            WithdrawTaxReturnOp . WithdrawTaxReturnRequest (T.pack i) <$> required "--reason" a
        [period] -> do
            amends <- case text "--amends" a of
                Just original ->
                    Just . AmendsRequest original (flag "--by-authority" a) <$> required "--reason" a
                Nothing -> Nothing <$ guard (null (flags a) && isNothing (text "--reason" a))
            fmap RecordTaxReturnOp $
                RecordTaxReturnRequest (T.pack period)
                    <$> (text "--of" a >>= (`lookup` taxWords))
                    <*> day "--on" a
                    <*> pure (text "--report" a)
                    <*> pure amends
        _ -> Nothing
    where
        taxWords =
            [ ("income", Filed.IncomeTax)
            , ("consumption", Filed.ConsumptionTax)
            , ("corporate", Filed.CorporateTax)
            , ("resident", Filed.ResidentTax)
            , ("business", Filed.BusinessTax)
            , ("depreciable-asset", Filed.DepreciableAssetTax)
            ]
