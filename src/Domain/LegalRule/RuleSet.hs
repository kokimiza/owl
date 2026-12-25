-- | 規則の組と、対象と日に合う規則の選択（設計書 6.19）。
module Domain.LegalRule.RuleSet
    ( RuleSetVersion (..)
    , ruleSetVersionText
    , mkRuleSetVersion
    , RuleSet (..)
    , ruleSetVersion
    , ruleSetRules
    , mkRuleSet
    , RuleGap (..)
    , selectRule
    , selectRuleOverlapping
    )
where

import Data.Data (Data)
import Data.List (partition, sortOn)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.LegalRule.Applicability
import Domain.LegalRule.Ref
import Domain.LegalRule.Rule
import Domain.LegalRule.Validation
import Domain.Shared.Text (isBlank)


-- | 規則の組の版（例：@jp-2027.1@）。
newtype RuleSetVersion = RuleSetVersion Text
    deriving stock (Data, Eq, Generic, Ord, Show)


ruleSetVersionText :: RuleSetVersion -> Text
ruleSetVersionText (RuleSetVersion t) = t


mkRuleSetVersion :: Text -> Maybe RuleSetVersion
mkRuleSetVersion t
    | isBlank t = Nothing
    | otherwise = Just (RuleSetVersion (T.strip t))


data RuleSet = RuleSet {
    storedSetVersion :: RuleSetVersion
    , storedRules :: [LegalRule]
    }
    deriving stock (Data, Eq, Generic, Show)


ruleSetVersion :: RuleSet -> RuleSetVersion
ruleSetVersion = storedSetVersion


ruleSetRules :: RuleSet -> [LegalRule]
ruleSetRules = storedRules


mkRuleSet :: RuleSetVersion -> [LegalRule] -> Either [RuleError] RuleSet
mkRuleSet v rs = case concatMap validateRule rs <> duplicates of
    [] -> Right (RuleSet v rs)
    errors -> Left errors
    where
        duplicates =
            [ DuplicateRuleVersion i n
            | ((i, n), count) <-
                Map.toList (Map.fromListWith (+) [((ruleId r, ruleVersion r), 1 :: Int) | r <- rs])
            , count > 1
            ]


-- | 規則を選べない理由。判定は要確認（NeedsReview）になる。
data RuleGap
    = NoRuleFor RuleId Day
    | AmbiguousRules RuleId [RuleVersion]
    | DraftOnly LegalRuleRef
    deriving stock (Data, Eq, Generic, Show)


-- | その日に効力のある版を選ぶ。確認済みの版を優先し、重なりや下書きだけの場合は選ばない。
selectRule :: RuleSet -> RuleId -> Subject -> Day -> Either RuleGap LegalRule
selectRule set i subject d = selectRuleOverlapping set i subject d d


{- | 期間と適用期間が重なる版を選ぶ（「令和 5 年 10 月 1 日から令和 8 年 9 月 30 日までの日の属する課税期間」のような規則）。
選び方は 'selectRule' と同じ（確認済みの版を優先し、重なりや下書きだけの場合は 'RuleGap'）。
-}
selectRuleOverlapping :: RuleSet -> RuleId -> Subject -> Day -> Day -> Either RuleGap LegalRule
selectRuleOverlapping set i subject from to = case (checked, drafts) of
    ([r], _) -> Right r
    ([], []) -> Left (NoRuleFor i from)
    ([], r : _) -> Left (DraftOnly (ruleRef r))
    (many, _) -> Left (AmbiguousRules i (map ruleVersion many))
    where
        (drafts, checked) =
            partition ((== Draft) . review) . sortOn ruleVersion $
                [ r
                | r <- ruleSetRules set
                , ruleId r == i
                , appliesFrom (effective r) <= to
                , maybe True (from <=) (appliesUntil (effective r))
                , appliesToSubject (appliesTo r) subject
                ]
