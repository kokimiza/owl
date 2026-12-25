-- | 引数の中の小さな書き方：明細・回答・方針の版・金額・取崩しの日。
module Interface.Cli.Operation.Word
    ( conditionAnswer
    , acknowledgements
    , reasoned
    , knownOn
    , lineOf
    , policyVersionOf
    , assignment
    , lineAmountOf
    , reverseOnOf
    , sideOf
    , templateLineOf
    )
where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Input
    ( AckRequest (..)
    , LineRequest (..)
    , ReverseOnRequest (..)
    , TemplateLineRequest (..)
    )
import Domain.Book.Account (Side (..))
import Domain.Shared.Text (isBlank)
import Interface.Catalog.Token (assignmentSign)
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Controller.Management.LineTag (tagRequestOf)


-- | 規則の前提への回答（@前提=yes|no@）。
conditionAnswer :: Text -> Maybe (Text, Bool)
conditionAnswer t = case T.breakOn "=" t of
    (condition, value)
        | not (T.null condition) -> (condition,) <$> (`lookup` [("=yes", True), ("=no", False)]) value
    _ -> Nothing


-- | @CHK=理由@ の承認（11.2 の @owl close --ack@）。
acknowledgements :: Args -> Maybe [AckRequest]
acknowledgements a = traverse ack (many "--ack" a)
    where
        ack t = case T.breakOn "=" t of
            (check, reason)
                | not (T.null check)
                , Just r <- T.stripPrefix "=" reason ->
                    Just (AckRequest check r)
            _ -> Nothing


-- | 理由だけを取る操作（@<動詞> <ID> --reason@）。
reasoned :: Args -> (Text -> Text -> Operation) -> String -> Maybe Operation
reasoned a make subject = make (T.pack subject) <$> required "--reason" a


-- | 記録の時点（@--known-on@）を取る訂正。
knownOn :: Args -> Maybe (Maybe Day)
knownOn = optionalDay "--known-on"


{- | 仕訳の明細 @<科目>[:<補助科目>]:<dr|cr>:<金額>[:<取引先>[:<期日>]]@（設計書 11.2 の @--line@）。
貸借の位置で補助科目の有無を見分ける。
-}
lineOf :: Text -> Maybe LineRequest
lineOf t = case T.splitOn ":" t of
    account : written -> do
        let
            (rest, tags) = break (T.isInfixOf assignmentSign) written
        l <- untagged account rest
        assigned <- traverse tagRequestOf tags
        pure l {lrTags = assigned}
    [] -> Nothing
    where
        untagged account = \case
            side : amount : more | Just s <- sideOf side -> build account Nothing s amount more
            subaccount : side : amount : more | Just s <- sideOf side -> build account (Just subaccount) s amount more
            _ -> Nothing
        build account subaccount side amount more = do
            value <- readMaybe (T.unpack amount)
            (counterparty, due) <- case more of
                [] -> Just (Nothing, Nothing)
                [cp] -> Just (Just cp, Nothing)
                [cp, d] -> (Just cp,) . Just <$> readMaybe (T.unpack d)
                _ -> Nothing
            guard (not (T.null account))
            pure (LineRequest account side value counterparty due Nothing Nothing subaccount [])


-- | 方針の版 @NAME\@V@。
policyVersionOf :: Text -> Maybe (Text, Integer)
policyVersionOf t = case T.breakOnEnd "@" t of
    (prefix, version)
        | Just name <- T.stripSuffix "@" prefix
        , not (T.null name) ->
            (name,) <$> readMaybe (T.unpack version)
    _ -> Nothing


-- | @名前=値@。どちらも空にできない。
assignment :: Text -> Maybe (Text, Text)
assignment t = case T.breakOn "=" t of
    (name, value)
        | not (isBlank name)
        , Just v <- T.stripPrefix "=" value
        , not (isBlank v) ->
            Just (name, v)
    _ -> Nothing


-- | 明細の番号ごとの金額（@番号=金額@）。
lineAmountOf :: Text -> Maybe (Int, Integer)
lineAmountOf t = do
    (line, amount) <- assignment t
    (,) <$> readMaybe (T.unpack line) <*> readMaybe (T.unpack amount)


-- | 期首の取崩しの日（@next-year@・@next-period@・日付）。
reverseOnOf :: Text -> Maybe ReverseOnRequest
reverseOnOf = \case
    "next-year" -> Just ReverseNextYear
    "next-period" -> Just ReverseNextPeriod
    word -> ReverseOnDay <$> readMaybe (T.unpack word)


sideOf :: Text -> Maybe Side
sideOf = (`lookup` [("dr", Debit), ("cr", Credit)])


-- | 仕訳辞書の明細 @<科目>[:<補助科目>]:<dr|cr>[:<金額>[:<取引先>]]@。金額は空欄にでき、展開のときに入れる。
templateLineOf :: Text -> Maybe TemplateLineRequest
templateLineOf t = case T.splitOn ":" t of
    account : side : rest | Just s <- sideOf side -> build account Nothing s rest
    account : subaccount : side : rest | Just s <- sideOf side -> build account (Just subaccount) s rest
    _ -> Nothing
    where
        build account subaccount side rest = do
            (amount, counterparty) <- case rest of
                [] -> Just (mempty, Nothing)
                [n] -> Just (n, Nothing)
                [n, cp] -> Just (n, Just cp)
                _ -> Nothing
            guard (not (T.null account))
            TemplateLineRequest account subaccount counterparty side
                <$> if T.null amount then Just Nothing else Just <$> readMaybe (T.unpack amount)
