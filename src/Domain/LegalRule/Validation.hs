-- | 法令の規則の自己検証。一次資料の URL だけを認める（FR-RUL-002）。
module Domain.LegalRule.Validation
    ( RuleError (..)
    , validateRule
    , isPrimarySource
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.List (group, sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorianValid)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Deadline.Types (DeadlineCategory (..), validDueOffset)
import Domain.LegalRule.Ref
import Domain.LegalRule.Rule
import Domain.Shared.Money (Money (..))
import Domain.Shared.Text (isBlank)


data RuleError
    = EmptySourceField RuleId RuleVersion Text
    | NotPrimarySource RuleId RuleVersion Text
    | MissingVerification RuleId RuleVersion
    | InvalidEffectivePeriod RuleId RuleVersion
    | InvalidRuleValue RuleId RuleVersion
    | DuplicateRuleVersion RuleId RuleVersion
    | EmptyRuleSetVersion
    deriving stock (Data, Eq, Generic, Show)


validateRule :: LegalRule -> [RuleError]
validateRule r =
    [EmptySourceField i v name | (name, field) <- fields, isBlank (field (source r))]
        <> [NotPrimarySource i v (url (source r)) | checked, not (isPrimarySource (url (source r)))]
        <> [MissingVerification i v | checked, isNothing (verifiedOn (source r))]
        <> [ InvalidEffectivePeriod i v
           | Just lastDay <- [appliesUntil (effective r)]
           , lastDay < appliesFrom (effective r)
           ]
        <> [InvalidRuleValue i v | not (validValue (value r))]
    where
        i = ruleId r
        v = ruleVersion r
        checked = review r /= Draft
        fields = [("authority", authority), ("title", title), ("url", url), ("provision", provision)]
        validValue = \case
            RetentionPeriod start years -> years >= 1 && validStart start
            Percentage p -> 0 <= p && p <= 1
            AmountCap m -> minor m >= 0
            Threshold m -> minor m >= 0
            MinimumCount n -> n >= 1
            Flag _ -> True
            AllocationOrder order -> length (group (sort (toList order))) == length order
            DeadlinePeriod deadline ->
                deadlineValueCategory deadline `elem` [TaxFiling, TaxPayment, Notification]
                    && validDueOffset (deadlineValueOffset deadline)
        validStart = \case
            DayAfterInNextYear m d -> isJust (fromGregorianValid 2001 m d)
            MonthsAfterPeriodEnd _ n _ -> n >= 0


{- | 一次資料（国税庁・e-Gov 法令検索・財務省）の URL か（FR-RUL-002）。解説記事だけを根拠にしない。
https で、ホスト名が一覧と完全に一致するものだけを認める（利用者情報やよく似た名前を通さない）。
-}
isPrimarySource :: Text -> Bool
isPrimarySource u = case T.stripPrefix "https://" u of
    Just rest -> T.takeWhile (`notElem` ['/', '?', '#']) rest `elem` primaryHosts
    Nothing -> False
    where
        primaryHosts =
            [ "www.nta.go.jp"
            , "nta.go.jp"
            , "elaws.e-gov.go.jp"
            , "laws.e-gov.go.jp"
            , "www.e-gov.go.jp"
            , "www.mof.go.jp"
            , "mof.go.jp"
            ]
