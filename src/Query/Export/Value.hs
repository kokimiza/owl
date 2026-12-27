-- | 出力の値の組み立て
module Query.Export.Value
    ( text
    , integer
    , maybeText
    , idText
    , dayText
    , timeText
    , maybeDay
    , moneyMinor
    , currencyText
    , inRange
    , scopeValue
    , envelope
    , cellOf
    , tableOf
    , nubOrdOn
    , refusePartialScope
    , statusObject
    , rationalText
    , percentText
    )
where

import Data.Maybe (fromMaybe, isJust)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Money (..), currency, minor)
import Query.Export.Document


-- 値の組み立て ---------------------------------------------------------------

text :: Text -> ExportValue
text = ValueText


integer :: Integer -> ExportValue
integer = ValueInteger


maybeText :: Maybe Text -> ExportValue
maybeText = maybe ValueNull ValueText


idText :: Id k -> Text
idText (Id uuid) = UUID.toText uuid


dayText :: Day -> Text
dayText = T.show


timeText :: UTCTime -> Text
timeText = T.pack . iso8601Show


maybeDay :: Maybe Day -> ExportValue
maybeDay = maybeText . fmap dayText


moneyMinor :: Money -> Text
moneyMinor = T.show . minor


currencyText :: Money -> Text
currencyText = T.show . currency


inRange :: ExportScope -> Day -> Bool
inRange scope day =
    all (<= day) (scopeFrom scope) && all (day <=) (scopeTo scope)


scopeValue :: ExportScope -> ExportValue
scopeValue scope =
    ValueObject
        [ ("from", maybeDay (scopeFrom scope))
        , ("to", maybeDay (scopeTo scope))
        , ("account_id", maybeText (idText <$> scopeAccount scope))
        , ("counterparty_id", maybeText (idText <$> scopeCounterparty scope))
        ]


-- | JSON の封筒（FR-INT-003：写しであり正本でないこと、暗号化されないこと）。
envelope :: Text -> ExportScope -> [ExportOmission] -> [(Text, ExportValue)] -> ExportValue
envelope kind scope omissions fields =
    ValueObject
        ( [ ("format", text "owl-export/1")
          , ("kind", text kind)
          , ("copy_not_original", ValueBool True)
          , ("encrypted", ValueBool False)
          , ("scope", scopeValue scope)
          , ("omissions", ValueList (map (text . omissionCode) omissions))
          ]
            <> fields
        )


-- | 表のセル：入れ子は @;@ でつなぎ、欠けた値は空にする（CSV の列は固定）。
cellOf :: ExportValue -> ExportValue
cellOf = \case
    ValueList values -> ValueText (T.intercalate ";" (map cellText values))
    ValueObject _ -> ValueText ""
    ValueNull -> ValueText ""
    value -> value
    where
        cellText = \case
            ValueText value -> value
            ValueInteger value -> T.show value
            ValueBool value -> if value then "true" else "false"
            _ -> ""


tableOf :: [(Text, Text)] -> [ExportValue] -> ExportTable
tableOf columns rows =
    ExportTable
        (map fst columns)
        (map snd columns)
        [[cellOf (fieldOf column row) | column <- map fst columns] | row <- rows]
    where
        fieldOf column = \case
            ValueObject pairs -> fromMaybe ValueNull (lookup column pairs)
            _ -> ValueNull


-- | キーで重複を取り除く（最初のものを残す）。
nubOrdOn :: Ord b => (a -> b) -> [a] -> [a]
nubOrdOn key = go Set.empty
    where
        go _ [] = []
        go seen (x : xs)
            | Set.member (key x) seen = go seen xs
            | otherwise = x : go (Set.insert (key x) seen) xs


{- | 完全な出力・hledger・専門家向け資料では、科目・取引先の部分フィルタを受けない。
部分だけを出すと貸借や全体像が崩れるため、黙って無視せず拒否する。
-}
refusePartialScope :: ExportScope -> Either ExportError ()
refusePartialScope scope
    | isJust (scopeAccount scope) || isJust (scopeCounterparty scope) =
        Left UnsupportedExportScope
    | otherwise = Right ()


statusObject :: Text -> [(Text, ExportValue)] -> ExportValue
statusObject code' fields = ValueObject (("code", text code') : fields)


rationalText :: Rational -> Text
rationalText value =
    T.show (numerator value) <> "/" <> T.show (denominator value)


-- | 税率の表示（例：@8%@・@0.5%@）。割り切れない値は分数のまま示し、丸めたように見せない。
percentText :: Rational -> Text
percentText value
    | denominator percent == 1 = T.show (numerator percent) <> "%"
    | denominator thousandths == 1 =
        T.show whole <> "." <> T.dropWhileEnd (== '0') (T.justifyRight 3 '0' (T.show part)) <> "%"
    | otherwise = rationalText value
    where
        percent = value * 100
        thousandths = percent * 1000
        (whole, part) = numerator thousandths `divMod` 1000
