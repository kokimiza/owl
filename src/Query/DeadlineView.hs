{- | 期限の一覧（設計書 6.27, FR-DLN-003）。

帳簿の状態（納税者の属性・契約台帳・完了記録）と、帳簿が採用した法令の
規則の組から、期間内の期限を根拠付きで導出する。税務系の規則は課税期間の
属性が指す規則の組（'profileRules'）から供給し、その組を採用していなければ
税務系の期限は出さず、足りない組の版を示す（黙って別の版で代用しない）。
-}
module Query.DeadlineView
    ( DeadlineView (..)
    , deadlineView
    , upcomingDeadlines
    )
where

import Data.List (nub, sortOn)
import Data.Time.Calendar (Day)

import Domain.Book.State
    ( BookState
    , bookContracts
    , bookDeadlines
    , bookLegalRules
    , bookTaxpayer
    )
import Domain.Contract (findAllContracts)
import Domain.Deadline
    ( Deadline (..)
    , completionOn
    , deadlineRuleFromLegalRule
    , deriveContractDeadlines
    , deriveTaxDeadlines
    , findCompletion
    )
import Domain.LegalRule
    ( EffectivePeriod (..)
    , LegalRule (effective)
    , RuleSetVersion
    , findRuleSet
    , ruleSetRules
    )
import Domain.Shared.DateRange (rangeEnd)
import Domain.Taxpayer (PeriodProfile (..), currentProfiles, findTaxpayer)


data DeadlineView = DeadlineView {
    viewDeadlines :: [Deadline]
    , viewMissingRuleSets :: [RuleSetVersion]
    -- ^ 属性が指すが帳簿に採用されていない規則の組の版。
    , viewHasTaxpayer :: Bool
    }
    deriving stock (Eq, Show)


-- | 期間 [from, until] の期限を期限日の順に返す。完了記録は期限に付けて示す。
deadlineView :: Day -> Day -> BookState -> DeadlineView
deadlineView from end state =
    DeadlineView {
        viewDeadlines = sortOn deadlineDueOn (taxDeadlines <> contractDeadlines)
        , viewMissingRuleSets = missing
        , viewHasTaxpayer = maybe False (const True) taxpayer
        }
    where
        taxpayer = findTaxpayer (bookTaxpayer state)
        profiles = maybe [] currentProfiles taxpayer
        missing =
            nub
                [ profileRules profile
                | profile <- profiles
                , maybe True (const False) (findRuleSet (profileRules profile) (bookLegalRules state))
                ]
        taxDeadlines =
            [ markCompleted deadline
            | profile <- profiles
            , Just set <- [findRuleSet (profileRules profile) (bookLegalRules state)]
            , let
                rules =
                    [ rule
                    | legal <- ruleSetRules set
                    , effectiveOnPeriodEnd legal profile
                    , Just rule <- [deadlineRuleFromLegalRule legal]
                    ]
            , deadline <- deriveTaxDeadlines from end rules [profile]
            ]
        contractDeadlines =
            map markCompleted $
                deriveContractDeadlines from end (findAllContracts (bookContracts state))
        markCompleted deadline =
            deadline {
                deadlineCompletedOn =
                    completionOn <$> findCompletion (deadlineKey deadline) (bookDeadlines state)
                }
        effectiveOnPeriodEnd legal profile =
            let
                period = effective legal
                periodEnd = rangeEnd (profileRange profile)
            in
                appliesFrom period <= periodEnd
                    && maybe True (periodEnd <=) (appliesUntil period)


-- | 期限だけが要る場合の近道。
upcomingDeadlines :: Day -> Day -> BookState -> [Deadline]
upcomingDeadlines from end = viewDeadlines . deadlineView from end
