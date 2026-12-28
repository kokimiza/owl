{- | コントローラー：取引情報と仕訳明細表の記録（要件 7.1）。
明細表は @貸借|科目|金額|補助科目|部門|税区分|税込税抜|税額|支払期日|取引先|摘要|分類@ を
@;@ で区切り、末尾の列は省略できる。消込対象は @科目|発生明細|今回明細番号|金額@ を @;@ で区切る。
-}
module Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionFields
    , transactionRequest
    , transactionUseCase
    )
where

import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Transaction.RecordTransaction
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (TaxTreatment)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (toEither)
import Domain.Tax.LineRateService (LineTaxInput (..))
import Interface.Catalog.Token
    ( decimalPoint
    , defaultFactKind
    , defaultPost
    , defaultTreatment
    , digitSeparator
    , factKindTokens
    , listSeparator
    , percentSign
    , sideTokens
    , taxInclusiveTokens
    , taxTreatmentTokens
    , tokenOf
    , transactionFieldSeparator
    , transactionLineSeparator
    , treatmentTokens
    )
import Interface.Controller.Form
import Interface.Controller.Management.LineTag (tagRequestOf)


data TransactionField
    = KindField
    | DateField
    | DescriptionField
    | CounterpartyField
    | LinesField
    | EvidenceField
    | ClearingsField
    | TreatmentField
    | ReasonField
    | ManualReasonField
    | PostField
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値。今日の日付の仕入を、まず下書きとして記録する。
transactionFields :: Day -> [(TransactionField, Text)]
transactionFields today =
    [ (KindField, tokenOf factKindTokens defaultFactKind)
    , (DateField, showDay today)
    , (DescriptionField, mempty)
    , (CounterpartyField, mempty)
    , (LinesField, initialLines)
    , (EvidenceField, mempty)
    , (ClearingsField, mempty)
    , (TreatmentField, tokenOf treatmentTokens defaultTreatment)
    , (ReasonField, mempty)
    , (ManualReasonField, mempty)
    , (PostField, tokenOf yesNo defaultPost)
    ]
    where
        initialLines =
            T.intercalate
                (T.singleton transactionLineSeparator)
                [ tokenOf sideTokens side <> T.replicate 3 (T.singleton transactionFieldSeparator)
                | side <- [Debit, Credit]
                ]


transactionRequest
    :: Form TransactionField -> Either [FieldError TransactionField] RecordTransactionRequest
transactionRequest form =
    toEither
        ( RecordTransactionRequest
            <$> choice form KindField factKindTokens
            <*> date form DateField
            <*> text form DescriptionField
            <*> optional form CounterpartyField
            <*> parsed form LinesField parseLines NotTransactionLines
            <*> choice form TreatmentField treatmentTokens
            <*> optional form ReasonField
            <*> optional form ManualReasonField
            <*> parsed form EvidenceField (Just . parseEvidence) NotTransactionLines
            <*> parsed form ClearingsField parseClearings NotClearingTargets
            <*> choice form PostField yesNo
        )


parseEvidence :: Text -> [Text]
parseEvidence = filter (not . T.null) . map T.strip . T.split (== listSeparator)


parseLines :: Text -> Maybe (NonEmpty TransactionLineRequest)
parseLines raw = case traverse parseLine segments of
    Just (line : rest) -> Just (line :| rest)
    _ -> Nothing
    where
        segments = filter (not . T.null) (map T.strip (T.split (== transactionLineSeparator) raw))


parseLine :: Text -> Maybe TransactionLineRequest
parseLine raw = case map T.strip (T.split (== transactionFieldSeparator) raw) of
    fields@(side : account : amountText : rest)
        | length fields <= 12
        , not (T.null account) ->
            TransactionLineRequest account (present (at 0 rest))
                <$> lookup side sideTokens
                <*> readAmount amountText
                <*> pure (present (at 6 rest))
                <*> pure (present (at 1 rest))
                <*> taxOf rest
                <*> dueOf rest
                <*> pure (present (at 7 rest))
                <*> traverse
                    tagRequestOf
                    (filter (not . T.null) (T.split (== listSeparator) (fromMaybe mempty (at 8 rest))))
    _ -> Nothing
    where
        at i xs = case drop i xs of
            x : _ -> Just x
            [] -> Nothing
        present = (>>= \value -> if T.null value then Nothing else Just value)
        taxOf rest = case present (at 2 rest) of
            Nothing -> Just Nothing
            Just treatment ->
                (\(kind, rate) inclusive taxAmount -> Just (LineTaxInput kind rate inclusive taxAmount))
                    <$> readTreatment treatment
                    <*> inclusiveOf rest
                    <*> taxAmountOf rest
        inclusiveOf rest = case present (at 3 rest) of
            Nothing -> Just (Just True)
            Just value -> lookup value taxInclusiveTokens
        taxAmountOf rest = case present (at 4 rest) of
            Nothing -> Just Nothing
            Just value -> Just <$> readAmount value
        dueOf rest = case present (at 5 rest) of
            Nothing -> Just Nothing
            Just value -> Just <$> iso8601ParseM (T.unpack value)


-- | 区分と、その後ろに書いた税率（例：@軽減（飲食料品）8%@）。
readTreatment :: Text -> Maybe (TaxTreatment, Maybe Rational)
readTreatment raw =
    listToMaybe
        [ (kind, rate)
        | (token, kind) <- taxTreatmentTokens
        , Just rest <- [T.stripPrefix token raw]
        , Just rate <- [rateOf (T.strip rest)]
        ]
    where
        rateOf rest
            | T.null rest = Just Nothing
            | otherwise = Just <$> (readPercent =<< T.stripSuffix percentSign rest)


-- | 百分率（小数も可）を、二進小数を経ずに割合にする。
readPercent :: Text -> Maybe Rational
readPercent raw = case T.splitOn decimalPoint raw of
    [whole] -> (/ 100) . fromInteger <$> readDigits whole
    [whole, part] ->
        (\w p -> (fromInteger w + fromInteger p / 10 ^ T.length part) / 100)
            <$> readDigits whole
            <*> readDigits part
    _ -> Nothing


parseClearings :: Text -> Maybe [ClearingTargetRequest]
parseClearings raw
    | isBlank raw = Just []
    | otherwise = traverse parseClearing segments
    where
        segments = filter (not . T.null) (map T.strip (T.split (== transactionLineSeparator) raw))
        parseClearing segment = case map T.strip (T.split (== transactionFieldSeparator) segment) of
            [account, origination, line, amountText]
                | not (T.null account)
                , not (T.null origination) ->
                    ClearingTargetRequest account origination
                        <$> readDigits line
                        <*> readAmount amountText
            _ -> Nothing


readAmount :: Text -> Maybe Integer
readAmount = readDigits . T.filter (/= digitSeparator)


-- | 数字だけの並び（空・符号・空白は受け付けない）。
readDigits :: Read a => Text -> Maybe a
readDigits value
    | not (T.null value) && T.all isDigit value = readMaybe (T.unpack value)
    | otherwise = Nothing


transactionUseCase
    :: Form TransactionField -> Either [FieldError TransactionField] (UseCase RecordTransactionResponse)
transactionUseCase form = (\r env s -> recordTransaction env s r) <$> transactionRequest form
